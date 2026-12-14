;;; xdg-open-with.el --- Open files in external apps via XDG and favorites -*- lexical-binding: t; -*-

;; Author: inrosk <35920940+inrosk@users.noreply.github.com>
;; Maintainer: inrosk <35920940+inrosk@users.noreply.github.com>
;; URL: https://github.com/inrosk/xdg-open-with.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: files, dired, tools, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Open one or more files or directories in external applications from
;; Dired, file buffers, Embark, or anywhere via `M-x xdg-open-with'.
;;
;; Marked files are grouped by MIME type so each type gets its own
;; application prompt.  The completion menu combines user-configured
;; favorites (`xdg-open-with-favorites'), the system default handler,
;; installed XDG `.desktop' entries, and an optional ad-hoc command
;; prompt.
;;
;; Works on operating systems and desktop environments implementing the
;; freedesktop.org XDG Desktop Entry and MIME Applications
;; specifications.

;;; Code:

(require 'cl-lib)
(require 'dired)
(require 'mailcap)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'xdg)

(defgroup xdg-open-with nil
  "Open files in external applications using XDG entries and favorites."
  :group 'files
  :prefix "xdg-open-with-")

(defcustom xdg-open-with-favorites nil
  "Alist mapping MIME patterns to favorite application specs.
Each entry has the form (PATTERN . SPECS), where PATTERN is either an
exact MIME type (such as \"application/pdf\") or a regular expression
matched against a file's MIME type (such as \"^image/\").

Each element of SPECS is a plist supporting these keys:
  :label        Display name in the completion UI (defaults to program).
  :command      Program string, or list (PROGRAM ARG...).
  :can-multi    Non-nil if the app accepts multiple files in one call.
  :dynamic-args List of zero-argument functions (or a single function)
                returning a string or list of strings appended as args.
  :terminal     Non-nil to launch inside `xdg-open-with-terminal-command'.
  :directory    Working directory string (or zero-arg function) for launch."
  :type '(alist :key-type (string :tag "MIME type or regexp")
                :value-type
                (repeat (plist :tag "Application spec"
                               :options (:label :command :can-multi
                                         :dynamic-args :terminal :directory)))))

(defcustom xdg-open-with-menu-style 'unified
  "How applications are presented in `completing-read'.
- `unified': show favorites, the system default, and XDG applications in
  a single grouped menu.
- `two-step': show favorites, the system default, and a \"Choose
  application...\" entry that opens a second prompt with XDG apps."
  :type '(choice (const :tag "Single grouped menu" unified)
                 (const :tag "Two-step menu" two-step)))

(defcustom xdg-open-with-mime-detector 'auto
  "Method used by `xdg-open-with-mime-type' to detect file MIME types.
Directories always resolve directly to \"inode/directory\".
- `auto': fast lookup via XDG `mime/globs2' (cached in memory), falling
  back to `file(1)', `gio', `xdg-mime', then `mailcap' when an extension
  is absent or ambiguous.
- `xdg-mime': always run `xdg-mime query filetype'.
- `file': always run `file --mime-type -bL'.
- A function called with one argument (an expanded file path) returning
  a MIME type string."
  :type '(choice (const :tag "Automatic (globs2, file, gio, xdg-mime)" auto)
                 (const :tag "xdg-mime" xdg-mime)
                 (const :tag "file(1)" file)
                 (function :tag "Custom detector")))

(defcustom xdg-open-with-terminal-command nil
  "Command prefix used to launch `Terminal=true' apps and `:terminal' favorites.
When a list of strings (for example \\='(\"alacritty\" \"-e\")), the
application command is appended to it.  When nil, check the `TERMINAL'
environment variable and common terminal emulators in variable `exec-path'."
  :type '(choice (const :tag "Auto-detect terminal" nil)
                 (repeat :tag "Command and arguments" string)))

(defcustom xdg-open-with-confirm-threshold 3
  "Minimum file count requiring confirmation for separate app instances.
Applies when launching an application that cannot take multiple files at
once.  Set to nil to disable confirmation."
  :type '(choice (const :tag "Never confirm" nil) integer))

(defcustom xdg-open-with-allow-custom-command t
  "When non-nil, include a \"Custom command...\" candidate in the menu."
  :type 'boolean)

(defcustom xdg-open-with-ignore-no-display t
  "When non-nil, omit `.desktop' entries marked Hidden or NoDisplay.
Also skips entries whose `TryExec' binary cannot be found in variable
`exec-path'."
  :type 'boolean)

(defcustom xdg-open-with-follow-mime-subclasses t
  "When non-nil, follow freedesktop `mime/subclasses' inheritance.
For example, `text/org' and `application/json' inherit applications and
default handlers registered for `text/plain' when none are registered
for the more specific subtype."
  :type 'boolean)

(defcustom xdg-open-with-remember-last t
  "When non-nil, remember the last selected application per MIME type.
The remembered candidate is promoted to the top of the completion list
and passed as the default to `completing-read', so pressing RET reuses
it immediately.  Choices are stored in `xdg-open-with-history', which
can be added to `savehist-additional-variables' for persistence."
  :type 'boolean)

(defvar xdg-open-with-history nil
  "Alist of (MIME . LABEL) recording the last chosen app per MIME type.
Add this variable to `savehist-additional-variables' to persist choices
across Emacs sessions.")

(defvar xdg-open-with--subclasses-cache nil
  "Cached hash table mapping MIME types to parent MIME types from XDG.")

(defvar xdg-open-with--globs-cache nil
  "Cached hash table mapping lowercase `*.ext' suffixes to (WEIGHT . MIMES).")

(defvar xdg-open-with--desktop-cache (make-hash-table :test #'equal)
  "Cache mapping `.desktop' file paths to (MTIME . ENTRY-PLIST).")

(defconst xdg-open-with--uri-allowed-chars
  (let ((table (copy-sequence url-path-allowed-chars)))
    (aset table ?% nil)
    table)
  "Character table for RFC 8089 `file://' URI path percent-encoding.")

;;; MIME detection and file grouping

(defun xdg-open-with--run-stdout (program &rest args)
  "Run PROGRAM with ARGS synchronously and return trimmed stdout, or nil."
  (when (executable-find program)
    (with-temp-buffer
      (when (eql 0 (apply #'call-process program nil (current-buffer) nil args))
        (let ((out (string-trim (buffer-string))))
          (unless (string-empty-p out) out))))))

(defun xdg-open-with--load-globs ()
  "Load and cache XDG `mime/globs2' suffix rules into a hash table.
Maps lowercase suffix (without leading \"*.\") to (MAX-WEIGHT . MIMES)."
  (or xdg-open-with--globs-cache
      (let ((table (make-hash-table :test #'equal)))
        (dolist (dir (cons (xdg-data-home) (xdg-data-dirs)))
          (let ((file (expand-file-name "mime/globs2" dir)))
            (when (file-readable-p file)
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (while (not (eobp))
                  (unless (eq (char-after) ?#)
                    (let* ((line (buffer-substring-no-properties
                                  (line-beginning-position)
                                  (line-end-position)))
                           (parts (split-string line ":")))
                      (when (>= (length parts) 3)
                        (let ((weight (string-to-number (nth 0 parts)))
                              (mime (nth 1 parts))
                              (pattern (nth 2 parts)))
                          ;; Index simple *.ext and compound *.a.b globs.
                          (when (and (> weight 0)
                                     (string-prefix-p "*." pattern)
                                     (not (string-match-p "[*?\\[]" pattern 2)))
                            (let* ((suffix (downcase (substring pattern 2)))
                                   (cur (gethash suffix table)))
                              (cond
                               ((or (null cur) (> weight (car cur)))
                                (puthash suffix (cons weight (list mime)) table))
                               ((= weight (car cur))
                                (unless (member mime (cdr cur))
                                  (setcdr cur (cons mime (cdr cur))))))))))))
                  (forward-line 1))))))
        (setq xdg-open-with--globs-cache table))))

(defun xdg-open-with--glob-mime (path)
  "Return unambiguous MIME type for PATH from XDG `mime/globs2', or nil."
  (let* ((name (downcase (file-name-nondirectory path)))
         (table (xdg-open-with--load-globs))
         (dot1 (string-match "\\." name)))
    (when (and dot1 (> dot1 0))
      ;; Try compound suffix (e.g. "tar.gz") before final extension ("gz").
      (let* ((tail (substring name (1+ dot1)))
             (last-ext (file-name-extension name))
             (candidates (if (and last-ext (not (string= tail last-ext)))
                             (list tail last-ext)
                           (list tail))))
        (cl-loop for ext in candidates
                 for entry = (gethash ext table)
                 when entry
                 return (when (= (length (cdr entry)) 1)
                          (cadr entry)))))))

(defun xdg-open-with--gio-mime (path)
  "Return MIME type for PATH using `gio info', or nil."
  (when-let* ((out (xdg-open-with--run-stdout
                    "gio" "info" "-a" "standard::content-type" path)))
    (when (string-match "standard::content-type:[ \t]+\\([^ \t\n]+\\)" out)
      (match-string 1 out))))

(defun xdg-open-with--file-mime-batch (paths)
  "Return alist of (PATH . MIME) for PATHS using one `file' invocation."
  (when (and paths (executable-find "file"))
    (with-temp-buffer
      (when (eql 0 (apply #'call-process "file" nil (current-buffer) nil
                          "--mime-type" "-bL" "--" paths))
        (let ((lines (split-string (string-trim-right (buffer-string) "\n")
                                   "\n" nil)))
          (when (= (length lines) (length paths))
            (cl-mapcar (lambda (p m) (cons p (string-trim m))) paths lines)))))))

(defun xdg-open-with--sniff-mime (path)
  "Determine MIME type for PATH by inspecting file contents or extension."
  (or (xdg-open-with--run-stdout "file" "--mime-type" "-bL" "--" path)
      (xdg-open-with--gio-mime path)
      (xdg-open-with--run-stdout "xdg-mime" "query" "filetype" path)
      (when-let* ((ext (file-name-extension path)))
        (mailcap-extension-to-mime ext))
      "application/octet-stream"))

;;;###autoload
(defun xdg-open-with-mime-type (file)
  "Return the MIME type string for local FILE or directory."
  (let ((path (expand-file-name file)))
    (cond
     ((file-directory-p path) "inode/directory")
     ((functionp xdg-open-with-mime-detector)
      (or (funcall xdg-open-with-mime-detector path)
          (user-error "Could not determine MIME type for %s" path)))
     ((eq xdg-open-with-mime-detector 'xdg-mime)
      (or (xdg-open-with--run-stdout "xdg-mime" "query" "filetype" path)
          (user-error "Failed to query MIME type with xdg-mime for %s" path)))
     ((eq xdg-open-with-mime-detector 'file)
      (or (xdg-open-with--run-stdout "file" "--mime-type" "-bL" "--" path)
          (user-error "Failed to query MIME type with file for %s" path)))
     (t
      (or (xdg-open-with--glob-mime path)
          (xdg-open-with--sniff-mime path))))))

;;;###autoload
(defun xdg-open-with-group-files (files)
  "Group FILES into an alist of (MIME . FILE-LIST), preserving order."
  (let ((resolved (make-hash-table :test #'equal))
        unresolved)
    ;; Fast pass: directories, globs2, or explicit detectors.
    (if (eq xdg-open-with-mime-detector 'auto)
        (progn
          (dolist (file files)
            (let ((path (expand-file-name file)))
              (cond
               ((file-directory-p path)
                (puthash file "inode/directory" resolved))
               ((when-let* ((m (xdg-open-with--glob-mime path)))
                  (puthash file m resolved)
                  t))
               (t (push (cons file path) unresolved)))))
          ;; Batch-sniff all remaining unresolved files in a single `file' call.
          (when unresolved
            (setq unresolved (nreverse unresolved))
            (let ((batch (xdg-open-with--file-mime-batch
                          (mapcar #'cdr unresolved))))
              (dolist (pair unresolved)
                (let* ((file (car pair))
                       (path (cdr pair))
                       (mime (or (cdr (assoc path batch))
                                 (xdg-open-with--sniff-mime path))))
                  (puthash file mime resolved))))))
      (dolist (file files)
        (puthash file (xdg-open-with-mime-type file) resolved)))
    (let (groups)
      (dolist (file files)
        (let* ((mime (gethash file resolved))
               (cell (assoc mime groups)))
          (if cell
              (setcdr cell (cons file (cdr cell)))
            (push (list mime file) groups))))
      (mapcar (lambda (cell)
                (cons (car cell) (nreverse (cdr cell))))
              (nreverse groups)))))

;;; Desktop entry discovery and Exec expansion

(defun xdg-open-with--load-subclasses ()
  "Load and cache XDG `mime/subclasses' parent mappings."
  (or xdg-open-with--subclasses-cache
      (let ((table (make-hash-table :test #'equal)))
        (dolist (dir (cons (xdg-data-home) (xdg-data-dirs)))
          (let ((file (expand-file-name "mime/subclasses" dir)))
            (when (file-readable-p file)
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (while (not (eobp))
                  (let ((line (string-trim
                               (buffer-substring-no-properties
                                (line-beginning-position)
                                (line-end-position)))))
                    (unless (or (string-empty-p line)
                                (string-prefix-p "#" line))
                      (let ((parts (split-string line)))
                        (when (>= (length parts) 2)
                          (let ((child (nth 0 parts))
                                (parent (nth 1 parts)))
                            (unless (member parent (gethash child table))
                              (puthash child
                                       (append (gethash child table)
                                               (list parent))
                                       table)))))))
                  (forward-line 1))))))
        (setq xdg-open-with--subclasses-cache table))))

(defun xdg-open-with--mime-ancestry (mime)
  "Return ordered list of MIME and its inherited parent MIME types."
  (if (not xdg-open-with-follow-mime-subclasses)
      (list mime)
    (let ((subclasses (xdg-open-with--load-subclasses))
          (visited (make-hash-table :test #'equal))
          (queue (list mime))
          result)
      (puthash mime t visited)
      (while queue
        (let ((cur (pop queue)))
          (push cur result)
          (dolist (parent (gethash cur subclasses))
            (unless (gethash parent visited)
              (puthash parent t visited)
              (setq queue (append queue (list parent)))))
          ;; Per Shared MIME-info spec, every text/* type subclasses text/plain.
          (when (and (string-prefix-p "text/" cur)
                     (not (gethash "text/plain" visited)))
            (puthash "text/plain" t visited)
            (setq queue (append queue (list "text/plain"))))))
      (nreverse result))))

(defun xdg-open-with--desktop-truthy-p (table key)
  "Return non-nil if KEY in desktop entry TABLE is \"true\"."
  (equal (downcase (or (gethash key table) "")) "true"))

(defun xdg-open-with--desktop-visible-p (table)
  "Return non-nil if desktop entry TABLE should be offered to the user."
  (and (gethash "Name" table)
       (gethash "Exec" table)
       (or (not xdg-open-with-ignore-no-display)
           (and (not (xdg-open-with--desktop-truthy-p table "Hidden"))
                (not (xdg-open-with--desktop-truthy-p table "NoDisplay"))
                (let ((try-exec (gethash "TryExec" table)))
                  (or (null try-exec)
                      (string-empty-p try-exec)
                      (file-executable-p try-exec)
                      (executable-find try-exec)))))))

(defun xdg-open-with--read-desktop-entry (path)
  "Read `.desktop' file at PATH into a plist (cached by mtime), or nil."
  (when (and path (file-readable-p path))
    (let* ((attrs (file-attributes path))
           (mtime (and attrs (file-attribute-modification-time attrs)))
           (cached (gethash path xdg-open-with--desktop-cache)))
      (if (and cached (equal (car cached) mtime))
          (cdr cached)
        (when-let* ((table (ignore-errors (xdg-desktop-read-file path))))
          (let ((entry (list :path path
                             :id (file-name-sans-extension
                                  (file-name-nondirectory path))
                             :name (gethash "Name" table)
                             :comment (or (gethash "Comment" table)
                                          (gethash "GenericName" table))
                             :exec (gethash "Exec" table)
                             :icon (gethash "Icon" table)
                             :working-dir (gethash "Path" table)
                             :terminal (xdg-open-with--desktop-truthy-p
                                        table "Terminal")
                             :table table)))
            (puthash path (cons mtime entry) xdg-open-with--desktop-cache)
            entry))))))

(defun xdg-open-with--desktop-apps-for-mime (mime)
  "Return visible desktop entry plists registered for MIME or its parents."
  (let ((seen-ids (make-hash-table :test #'equal))
        entries)
    (dolist (candidate-mime (xdg-open-with--mime-ancestry mime))
      (dolist (path (xdg-mime-apps candidate-mime))
        (when-let* ((entry (xdg-open-with--read-desktop-entry path))
                    (id (plist-get entry :id)))
          (unless (gethash id seen-ids)
            (puthash id t seen-ids)
            (when (xdg-open-with--desktop-visible-p (plist-get entry :table))
              (push entry entries))))))
    (nreverse entries)))

(defun xdg-open-with--default-desktop-entry (mime &optional desktop-entries)
  "Return the highest-priority desktop entry for MIME (or its parents), or nil.
`xdg-mime-apps' already returns handlers ordered by XDG priority (with
`mimeapps.list' defaults first).  DESKTOP-ENTRIES is used as fallback."
  (or (cl-loop for m in (xdg-open-with--mime-ancestry mime)
               for first = (car (xdg-mime-apps m))
               when first
               for entry = (xdg-open-with--read-desktop-entry first)
               when entry
               return entry)
      (car desktop-entries)))

(defun xdg-open-with--file-to-uri (file)
  "Convert expanded local FILE path to an RFC 8089 `file://' URI."
  (concat "file://"
          (url-hexify-string (expand-file-name file)
                             xdg-open-with--uri-allowed-chars)))

(defun xdg-open-with--tokenize-exec (exec)
  "Split desktop entry EXEC string into tokens per Desktop Entry Spec."
  (let ((len (length exec))
        (i 0)
        tokens current in-quote has-token)
    (while (< i len)
      (let ((ch (aref exec i)))
        (cond
         (in-quote
          (cond
           ((eq ch ?\")
            (setq in-quote nil))
           ((and (eq ch ?\\) (< (1+ i) len))
            (setq i (1+ i))
            (push (aref exec i) current))
           (t (push ch current))))
         ((memq ch '(?\s ?\t ?\n ?\r))
          (when has-token
            (push (apply #'string (nreverse current)) tokens)
            (setq current nil has-token nil)))
         ((eq ch ?\")
          (setq in-quote t has-token t))
         ((and (eq ch ?\\) (< (1+ i) len))
          (setq i (1+ i) has-token t)
          (push (aref exec i) current))
         (t
          (setq has-token t)
          (push ch current))))
      (setq i (1+ i)))
    (when has-token
      (push (apply #'string (nreverse current)) tokens))
    (nreverse tokens)))

(defun xdg-open-with--exec-can-multi-p (tokens)
  "Return non-nil if tokenized Exec TOKENS contains an unescaped %F or %U."
  (let ((case-fold-search nil))
    (cl-some (lambda (tok)
               (let ((i 0) (n (length tok)) found)
                 (while (and (< i (1- n)) (not found))
                   (if (eq (aref tok i) ?%)
                       (let ((next (aref tok (1+ i))))
                         (if (memq next '(?F ?U))
                             (setq found t)
                           (setq i (+ i 2))))
                     (setq i (1+ i))))
                 found))
             tokens)))

(defun xdg-open-with--expand-inline-token (token file entry)
  "Expand inline field codes in TOKEN for single FILE and desktop ENTRY.
Returns a cons (EXPANDED . USED-FILE-P)."
  (let ((i 0) (n (length token)) out used)
    (while (< i n)
      (if (and (eq (aref token i) ?%) (< (1+ i) n))
          (let ((code (aref token (1+ i))))
            (pcase code
              (?% (push "%" out))
              (?f (push file out) (setq used t))
              (?u (push (xdg-open-with--file-to-uri file) out) (setq used t))
              (?c (when-let* ((name (plist-get entry :name)))
                    (push name out)))
              (?k (when-let* ((path (plist-get entry :path)))
                    (push path out)))
              ;; Deprecated or unsupported inline codes expand to empty.
              (_ nil))
            (setq i (+ i 2)))
        (push (char-to-string (aref token i)) out)
        (setq i (1+ i))))
    (cons (apply #'concat (nreverse out)) used)))

(defun xdg-open-with--expand-desktop-tokens (tokens files entry)
  "Expand desktop Exec TOKENS with FILES and ENTRY into one argv list."
  (let ((uris (mapcar #'xdg-open-with--file-to-uri files))
        (first-file (car files))
        (first-uri (xdg-open-with--file-to-uri (car files)))
        out used-files)
    (dolist (tok tokens)
      (pcase tok
        ("%f" (push first-file out) (setq used-files t))
        ("%u" (push first-uri out) (setq used-files t))
        ("%F" (dolist (f files) (push f out)) (setq used-files t))
        ("%U" (dolist (u uris) (push u out)) (setq used-files t))
        ("%i" (when-let* ((icon (plist-get entry :icon)))
                (unless (string-empty-p icon)
                  (push "--icon" out)
                  (push icon out))))
        ("%c" (when-let* ((name (plist-get entry :name)))
                (push name out)))
        ("%k" (when-let* ((path (plist-get entry :path)))
                (push path out)))
        ((or "%d" "%D" "%n" "%N" "%v" "%m") nil)
        (_
         (pcase-let ((`(,expanded . ,used)
                      (xdg-open-with--expand-inline-token tok first-file entry)))
           (when used (setq used-files t))
           (push expanded out)))))
    (setq out (nreverse out))
    (unless used-files
      (setq out (append out files)))
    out))

(defun xdg-open-with--desktop-commands (entry files)
  "Build a list of argv lists for launching desktop ENTRY on FILES.
Returns (CAN-MULTI . COMMANDS)."
  (let* ((exec (plist-get entry :exec))
         (tokens (xdg-open-with--tokenize-exec exec))
         (can-multi (xdg-open-with--exec-can-multi-p tokens)))
    (unless tokens
      (user-error "Desktop entry %s has an empty Exec field"
                  (or (plist-get entry :name) (plist-get entry :path))))
    (cons can-multi
          (if can-multi
              (list (xdg-open-with--expand-desktop-tokens tokens files entry))
            (mapcar (lambda (file)
                      (xdg-open-with--expand-desktop-tokens
                       tokens (list file) entry))
                    files)))))

;;; Favorites and dynamic arguments

(defun xdg-open-with--favorites-for-mime (mime)
  "Return favorite app specs from `xdg-open-with-favorites' matching MIME."
  (cl-loop for (pattern . specs) in xdg-open-with-favorites
           when (or (string= pattern mime)
                    (ignore-errors (string-match-p pattern mime)))
           append specs))

(defun xdg-open-with--eval-dynamic-args (app-spec)
  "Evaluate `:dynamic-args' in APP-SPEC into a flat list of strings."
  (let* ((raw (plist-get app-spec :dynamic-args))
         (fns (if (functionp raw) (list raw) raw))
         result)
    (dolist (fn fns)
      (when (functionp fn)
        (let ((val (funcall fn)))
          (cond
           ((null val))
           ((stringp val) (push val result))
           ((listp val)
            (dolist (item val)
              (when item
                (push (if (stringp item) item (format "%s" item)) result))))
           (t (push (format "%s" val) result))))))
    (nreverse result)))

(defun xdg-open-with--favorite-commands (app-spec files)
  "Build (CAN-MULTI . COMMANDS) for favorite APP-SPEC on FILES."
  (let* ((cmd (plist-get app-spec :command))
         (cmd-list (cond
                    ((stringp cmd) (split-string-shell-command cmd))
                    ((listp cmd) cmd)
                    (t (user-error "Invalid :command in favorite spec: %S" cmd))))
         (program (car cmd-list))
         (base-args (cdr cmd-list))
         (dyn-args (xdg-open-with--eval-dynamic-args app-spec))
         (all-args (append base-args dyn-args))
         (can-multi (and (plist-get app-spec :can-multi) t)))
    (unless (and (stringp program) (not (string-empty-p program)))
      (user-error "Favorite spec has no executable command: %S" app-spec))
    (cons can-multi
          (if can-multi
              (list (cons program (append all-args files)))
            (mapcar (lambda (file)
                      (cons program (append all-args (list file))))
                    files)))))

;;; Process spawning and terminal wrapping

(defun xdg-open-with--terminal-prefix ()
  "Return the terminal command prefix list for `Terminal=true' launches."
  (or xdg-open-with-terminal-command
      (when-let* ((env (getenv "TERMINAL"))
                  ((not (string-empty-p env))))
        (append (split-string-shell-command env) '("-e")))
      (cl-loop for spec in '(("x-terminal-emulator" "-e")
                             ("alacritty" "-e")
                             ("kitty" "--")
                             ("foot" "--")
                             ("wezterm" "start" "--")
                             ("konsole" "-e")
                             ("gnome-terminal" "--")
                             ("xterm" "-e"))
               when (executable-find (car spec))
               return spec)
      (user-error "No terminal emulator found; customize `xdg-open-with-terminal-command'")))

(defun xdg-open-with--confirm-many (app-name count can-multi)
  "Confirm launching COUNT separate instances of APP-NAME unless CAN-MULTI."
  (when (and (not can-multi)
             xdg-open-with-confirm-threshold
             (>= count xdg-open-with-confirm-threshold))
    (unless (y-or-n-p
             (format "Open %d separate instances of %s? " count app-name))
      (user-error "Aborted opening %d files" count))))

(defun xdg-open-with--spawn (command &optional terminal working-dir)
  "Launch COMMAND (list of strings) asynchronously and detached.
When TERMINAL is non-nil, wrap COMMAND with `xdg-open-with--terminal-prefix'.
When WORKING-DIR is an existing directory, run from there."
  (let* ((argv (if terminal
                   (append (xdg-open-with--terminal-prefix) command)
                 command))
         (default-directory
          (if (and (stringp working-dir) (file-directory-p working-dir))
              (file-name-as-directory working-dir)
            default-directory)))
    (make-process
     :name (format "xdg-open-with-%s" (file-name-nondirectory (car argv)))
     :command argv
     :connection-type 'pipe
     :noquery t)))

(defun xdg-open-with--launch-desktop (entry files)
  "Launch desktop ENTRY on FILES."
  (pcase-let* ((`(,can-multi . ,commands)
                (xdg-open-with--desktop-commands entry files))
               (name (or (plist-get entry :name) (plist-get entry :id)))
               (terminal (plist-get entry :terminal))
               (workdir (plist-get entry :working-dir)))
    (xdg-open-with--confirm-many name (length files) can-multi)
    (dolist (cmd commands)
      (xdg-open-with--spawn cmd terminal workdir))))

(defun xdg-open-with--launch-default (mime files &optional default-entry)
  "Open FILES with the system default handler for MIME.
Uses DEFAULT-ENTRY when provided, falling back to `xdg-open'."
  (if-let* ((entry (or default-entry
                       (xdg-open-with--default-desktop-entry mime))))
      (xdg-open-with--launch-desktop entry files)
    (unless (executable-find "xdg-open")
      (user-error "No default XDG handler or xdg-open found for %s" mime))
    (xdg-open-with--confirm-many "xdg-open" (length files) nil)
    (dolist (file files)
      (xdg-open-with--spawn (list "xdg-open" file)))))

(defun xdg-open-with--launch-favorite (app-spec files)
  "Open FILES using favorite APP-SPEC."
  (pcase-let* ((`(,can-multi . ,commands)
                (xdg-open-with--favorite-commands app-spec files))
               (label (or (plist-get app-spec :label) (caar commands)))
               (terminal (plist-get app-spec :terminal))
               (raw-dir (plist-get app-spec :directory))
               (workdir (if (functionp raw-dir) (funcall raw-dir) raw-dir)))
    (xdg-open-with--confirm-many label (length files) can-multi)
    (dolist (cmd commands)
      (xdg-open-with--spawn cmd terminal workdir))))

(defun xdg-open-with--launch-custom (files)
  "Prompt for an external command and launch it on FILES."
  (let* ((input (read-shell-command "Command: "))
         (tokens (split-string-shell-command input)))
    (unless tokens
      (user-error "Empty command"))
    (let* ((has-placeholder (or (member "%f" tokens) (member "%F" tokens)))
           (can-multi (or (member "%F" tokens) (not has-placeholder)))
           (commands
            (if can-multi
                (list
                 (if (member "%F" tokens)
                     (cl-mapcan (lambda (tok)
                                  (if (string= tok "%F")
                                      (copy-sequence files)
                                    (list tok)))
                                tokens)
                   (append tokens files)))
              (mapcar (lambda (file)
                        (mapcar (lambda (tok)
                                  (if (string= tok "%f") file tok))
                                tokens))
                      files))))
      (xdg-open-with--confirm-many (car tokens) (length files) can-multi)
      (dolist (cmd commands)
        (xdg-open-with--spawn cmd)))))

;;; History and completion UI

(defun xdg-open-with--mime-family (mime)
  "Return the major MIME family prefix for coherent history sharing, or nil."
  (cl-find-if (lambda (prefix) (string-prefix-p prefix mime))
              '("image/" "video/" "audio/" "text/")))

(defun xdg-open-with--last-choice (mime candidates)
  "Return the remembered label for MIME present in CANDIDATES, or nil."
  (when xdg-open-with-remember-last
    (let* ((labels (mapcar (lambda (c) (plist-get c :label)) candidates))
           (exact (cdr (assoc mime xdg-open-with-history))))
      (cond
       ((and exact (member exact labels)) exact)
       (t
        (when-let* ((family (xdg-open-with--mime-family mime)))
          (cl-loop for (hist-mime . hist-label) in xdg-open-with-history
                   when (and (string-prefix-p family hist-mime)
                             (member hist-label labels))
                   return hist-label)))))))

(defun xdg-open-with--record-choice (mime choice)
  "Remember CHOICE as the last selected candidate for MIME."
  (when (and xdg-open-with-remember-last
             (memq (plist-get choice :kind) '(favorite default desktop)))
    (let ((label (plist-get choice :label)))
      (setq xdg-open-with-history
            (cons (cons mime label)
                  (cl-remove mime xdg-open-with-history
                             :key #'car :test #'equal))))))

(defun xdg-open-with--promote-recent (candidates last-label)
  "Move candidate matching LAST-LABEL to the front of CANDIDATES."
  (if-let* ((last-label)
            (cand (cl-find-if (lambda (c) (equal (plist-get c :label) last-label))
                              candidates)))
      (let* ((rest (cl-remove cand candidates :count 1 :test #'eq))
             (promoted (copy-sequence cand)))
        (unless (equal (plist-get promoted :group) "Favorites")
          (setq promoted (plist-put promoted :group "Recent")))
        (cons promoted rest))
    candidates))

(defun xdg-open-with--favorite-annotation (app-spec)
  "Return a short command preview string for favorite APP-SPEC."
  (let ((cmd (plist-get app-spec :command)))
    (if (listp cmd) (string-join cmd " ") (or cmd ""))))

(defun xdg-open-with--disambiguate-desktop-entries (entries)
  "Return alist of (DISPLAY-LABEL . ENTRY) with unique labels for ENTRIES."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (let ((name (plist-get entry :name)))
        (puthash name (1+ (gethash name counts 0)) counts)))
    (mapcar (lambda (entry)
              (let* ((name (plist-get entry :name))
                     (label (if (> (gethash name counts 0) 1)
                                (format "%s (%s)" name (plist-get entry :id))
                              name)))
                (cons label entry)))
            entries)))

(defun xdg-open-with--make-candidates (mime favorites desktop-entries)
  "Build ordered candidate plists for MIME from FAVORITES and DESKTOP-ENTRIES."
  (let* ((default-entry (xdg-open-with--default-desktop-entry
                         mime desktop-entries))
         candidates)
    (dolist (spec favorites)
      (let ((label (or (plist-get spec :label)
                       (let ((cmd (plist-get spec :command)))
                         (if (listp cmd) (car cmd) cmd)))))
        (push (list :label label
                    :group "Favorites"
                    :annotation (xdg-open-with--favorite-annotation spec)
                    :kind 'favorite
                    :spec spec)
              candidates)))
    (if default-entry
        (push (list :label (format "Default (%s)" (plist-get default-entry :name))
                    :group "Default"
                    :annotation (or (plist-get default-entry :comment)
                                    "System default handler")
                    :kind 'default
                    :spec default-entry)
              candidates)
      (push (list :label "Default (xdg-open fallback)"
                  :group "Default"
                  :annotation (format "No default app registered for %s" mime)
                  :kind 'default
                  :spec nil)
            candidates))
    (if (eq xdg-open-with-menu-style 'two-step)
        (when desktop-entries
          (push (list :label "Choose application..."
                      :group "Applications"
                      :annotation "Select from installed XDG applications"
                      :kind 'choose
                      :spec nil)
                candidates))
      (dolist (pair (xdg-open-with--disambiguate-desktop-entries desktop-entries))
        (let ((label (car pair))
              (entry (cdr pair)))
          (push (list :label label
                      :group "Applications"
                      :annotation (or (plist-get entry :comment) "")
                      :kind 'desktop
                      :spec entry)
                candidates))))
    (when xdg-open-with-allow-custom-command
      (push (list :label "Custom command..."
                  :group "Other"
                  :annotation "Run an arbitrary external command"
                  :kind 'custom
                  :spec nil)
            candidates))
    (nreverse candidates)))

(defun xdg-open-with--complete-candidates (prompt candidates &optional default-label)
  "Run `completing-read' with PROMPT over CANDIDATES preserving order.
When DEFAULT-LABEL is non-nil, pass it as the default selection."
  (let* ((table (make-hash-table :test #'equal))
         (labels (mapcar (lambda (cand)
                           (let ((label (plist-get cand :label)))
                             ;; Ensure unique keys if a favorite shares a label.
                             (while (gethash label table)
                               (setq label (concat label " ")))
                             (puthash label cand table)
                             label))
                         candidates))
         (max-len (if labels (apply #'max (mapcar #'length labels)) 0))
         (annot-fn
          (lambda (cand-label)
            (when-let* ((cand (gethash cand-label table))
                        (note (plist-get cand :annotation))
                        ((not (string-empty-p note))))
              (concat (make-string (max 2 (- (+ max-len 2) (length cand-label))) ?\s)
                      (propertize note 'face 'completions-annotations)))))
         (group-fn
          (lambda (cand-label transform)
            (if transform
                cand-label
              (when-let* ((cand (gethash cand-label table)))
                (plist-get cand :group)))))
         (collection
          (lambda (string pred action)
            (if (eq action 'metadata)
                `(metadata
                  (display-sort-function . identity)
                  (cycle-sort-function . identity)
                  (annotation-function . ,annot-fn)
                  (group-function . ,group-fn))
              (complete-with-action action labels string pred))))
         (chosen (completing-read prompt collection nil t nil nil default-label)))
    (gethash chosen table)))

(defun xdg-open-with--choose-desktop-app (mime desktop-entries)
  "Prompt for an installed XDG desktop entry from DESKTOP-ENTRIES for MIME."
  (unless desktop-entries
    (user-error "No XDG desktop applications found for %s" mime))
  (let* ((cands
          (mapcar (lambda (pair)
                    (list :label (car pair)
                          :group "Applications"
                          :annotation (or (plist-get (cdr pair) :comment) "")
                          :kind 'desktop
                          :spec (cdr pair)))
                  (xdg-open-with--disambiguate-desktop-entries desktop-entries)))
         (choice (xdg-open-with--complete-candidates
                  (format "Open %s with: " mime) cands)))
    (plist-get choice :spec)))

;;; Target resolution

(defun xdg-open-with--interactive-files ()
  "Resolve interactive argument for `xdg-open-with' commands."
  (cond
   (current-prefix-arg
    (read-file-name "Open file: " nil nil t))
   ((or (minibufferp)
        (active-minibuffer-window)
        (bound-and-true-p embark--command))
    (read-file-name "Open file: " nil nil t))
   ((or (derived-mode-p 'dired-mode)
        (buffer-file-name))
    nil)
   (t
    (read-file-name "Open file: " nil nil t))))

(defun xdg-open-with--resolve-files (files)
  "Normalize FILES (string, list, or nil) into validated local paths."
  (let ((raw
         (cond
          ((stringp files) (list files))
          ((and files (listp files)) files)
          ((derived-mode-p 'dired-mode) (dired-get-marked-files))
          ((buffer-file-name) (list (buffer-file-name)))
          (t nil))))
    (unless raw
      (user-error "No files to open"))
    (mapcar (lambda (file)
              (unless (stringp file)
                (user-error "Invalid file target: %S" file))
              (let ((expanded (expand-file-name file)))
                (when (file-remote-p expanded)
                  (user-error "Remote files are not supported: %s" expanded))
                (unless (file-exists-p expanded)
                  (user-error "File does not exist: %s" expanded))
                expanded))
            raw)))

;;; Commands

;;;###autoload
(defun xdg-open-with (&optional files)
  "Open FILES in an external application grouped by MIME type.
When called interactively, opens marked Dired files, the current buffer's
file, Embark targets, or prompts (also forced with \\[universal-argument])."
  (interactive (list (xdg-open-with--interactive-files)))
  (let* ((targets (xdg-open-with--resolve-files files))
         (groups (xdg-open-with-group-files targets)))
    (dolist (group groups)
      (pcase-let* ((`(,mime . ,group-files) group)
                   (favorites (xdg-open-with--favorites-for-mime mime))
                   (desktop-entries (xdg-open-with--desktop-apps-for-mime mime))
                   (raw-candidates (xdg-open-with--make-candidates
                                    mime favorites desktop-entries))
                   (last-label (xdg-open-with--last-choice mime raw-candidates))
                   (candidates (xdg-open-with--promote-recent
                                raw-candidates last-label))
                   (count (length group-files))
                   (no-xdg (if desktop-entries "" " (no XDG apps)"))
                   (prompt (if (> count 1)
                               (format "Open %d %s files%s with: "
                                       count mime no-xdg)
                             (format "Open %s%s with: " mime no-xdg)))
                   (choice (xdg-open-with--complete-candidates
                            prompt candidates last-label)))
        (pcase (plist-get choice :kind)
          ('favorite
           (xdg-open-with--launch-favorite (plist-get choice :spec) group-files))
          ('default
           (xdg-open-with--launch-default
            mime group-files (plist-get choice :spec)))
          ('desktop
           (xdg-open-with--launch-desktop (plist-get choice :spec) group-files))
          ('choose
           (xdg-open-with--launch-desktop
            (xdg-open-with--choose-desktop-app mime desktop-entries)
            group-files))
          ('custom
           (xdg-open-with--launch-custom group-files)))
        (xdg-open-with--record-choice mime choice)))))

;;;###autoload
(defun xdg-open-with-parent-directory (&optional files)
  "Open the parent directory (or directories) of FILES via `xdg-open-with'."
  (interactive (list (xdg-open-with--interactive-files)))
  (let* ((targets (xdg-open-with--resolve-files files))
         (dirs (delete-dups
                (mapcar (lambda (f)
                          (file-name-directory (directory-file-name f)))
                        targets))))
    (xdg-open-with dirs)))

;;;###autoload
(defun xdg-open-with-directory (&optional directory)
  "Open DIRECTORY (defaulting to `default-directory') via `xdg-open-with'.
With prefix argument \\[universal-argument], prompt for DIRECTORY."
  (interactive
   (list (if current-prefix-arg
             (read-directory-name "Open directory: " nil nil t)
           default-directory)))
  (xdg-open-with (or directory default-directory)))

(provide 'xdg-open-with)
;;; xdg-open-with.el ends here
