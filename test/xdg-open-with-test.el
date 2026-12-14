;;; xdg-open-with-test.el --- Tests for xdg-open-with -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT test suite for `xdg-open-with'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'xdg-open-with)

(defun xdg-open-with-test--write-desktop (dir filename lines)
  "Write a `.desktop' file in DIR named FILENAME with LINES."
  (let ((path (expand-file-name filename dir)))
    (with-temp-file path
      (insert "[Desktop Entry]\nType=Application\n")
      (dolist (line lines)
        (insert line "\n")))
    path))

;;; URI and Exec parsing tests

(ert-deftest xdg-open-with-file-to-uri ()
  (should (equal (xdg-open-with--file-to-uri "/tmp/plain.png")
                 "file:///tmp/plain.png"))
  (should (equal (xdg-open-with--file-to-uri "/tmp/my file #1?100%.png")
                 "file:///tmp/my%20file%20%231%3F100%25.png"))
  (should (equal (xdg-open-with--file-to-uri "/tmp/zażółć.png")
                 "file:///tmp/za%C5%BC%C3%B3%C5%82%C4%87.png")))

(ert-deftest xdg-open-with-tokenize-exec ()
  (should (equal (xdg-open-with--tokenize-exec "mpv --fs %U")
                 '("mpv" "--fs" "%U")))
  (should (equal (xdg-open-with--tokenize-exec
                  "\"/opt/My App/bin\" --title \"Hello \\\"World\\\"\" %f")
                 '("/opt/My App/bin" "--title" "Hello \"World\"" "%f")))
  (should (equal (xdg-open-with--tokenize-exec "foo --pct %% --file=%f")
                 '("foo" "--pct" "%%" "--file=%f"))))

(ert-deftest xdg-open-with-desktop-exec-expansion ()
  (let ((entry (list :name "Viewer"
                     :icon "viewer-icon"
                     :path "/usr/share/applications/viewer.desktop"
                     :exec "viewer %i --title %c --from %k --pct %% %f --after")))
    (pcase-let ((`(,multi . ,cmds)
                 (xdg-open-with--desktop-commands entry '("/tmp/a.png" "/tmp/b.png"))))
      (should-not multi)
      (should (equal cmds
                     '(("viewer" "--icon" "viewer-icon" "--title" "Viewer"
                        "--from" "/usr/share/applications/viewer.desktop"
                        "--pct" "%" "/tmp/a.png" "--after")
                       ("viewer" "--icon" "viewer-icon" "--title" "Viewer"
                        "--from" "/usr/share/applications/viewer.desktop"
                        "--pct" "%" "/tmp/b.png" "--after"))))))
  ;; %U splices percent-encoded URIs in place in one command.
  (let ((entry (list :name "Player"
                     :exec "mpv --keep-open %U --really-quiet")))
    (pcase-let ((`(,multi . ,cmds)
                 (xdg-open-with--desktop-commands
                  entry '("/tmp/my clip.mp4" "/tmp/two.mp4"))))
      (should multi)
      (should (equal cmds
                     '(("mpv" "--keep-open"
                        "file:///tmp/my%20clip.mp4" "file:///tmp/two.mp4"
                        "--really-quiet"))))))
  ;; Inline %f inside a flag token.
  (let ((entry (list :name "Tool" :exec "tool --file=%f")))
    (pcase-let ((`(,multi . ,cmds)
                 (xdg-open-with--desktop-commands entry '("/tmp/a.txt"))))
      (should-not multi)
      (should (equal cmds '(("tool" "--file=/tmp/a.txt"))))))
  ;; No field code appends file at end, single-file mode.
  (let ((entry (list :name "Simple" :exec "simple --flag")))
    (pcase-let ((`(,multi . ,cmds)
                 (xdg-open-with--desktop-commands entry '("/tmp/a" "/tmp/b"))))
      (should-not multi)
      (should (equal cmds '(("simple" "--flag" "/tmp/a")
                            ("simple" "--flag" "/tmp/b"))))))
  ;; Escaped %%F is NOT treated as multi-file.
  (should-not (xdg-open-with--exec-can-multi-p '("foo" "%%F"))))

;;; Desktop discovery, visibility, and deduplication

(ert-deftest xdg-open-with-desktop-visibility-and-dedup ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let* ((a (xdg-open-with-test--write-desktop
                   dir "gimp.desktop"
                   '("Name=GIMP" "Comment=Image Editor" "Exec=gimp %U")))
               (b (xdg-open-with-test--write-desktop
                   dir "org.gimp.GIMP.desktop"
                   '("Name=GIMP" "Comment=Flatpak GIMP" "Exec=flatpak run org.gimp.GIMP %U")))
               (hidden (xdg-open-with-test--write-desktop
                        dir "hidden.desktop"
                        '("Name=HiddenApp" "Exec=true %f" "Hidden=true")))
               (nodisp (xdg-open-with-test--write-desktop
                        dir "nodisp.desktop"
                        '("Name=NoDisp" "Exec=true %f" "NoDisplay=true")))
               (missing (xdg-open-with-test--write-desktop
                         dir "missing.desktop"
                         '("Name=Missing" "Exec=nope %f"
                           "TryExec=definitely-nonexistent-binary-xyz"))))
          (cl-letf (((symbol-function 'xdg-mime-apps)
                     (lambda (_) (list a b hidden nodisp missing a))))
            (let* ((xdg-open-with-ignore-no-display t)
                   (entries (xdg-open-with--desktop-apps-for-mime "image/png"))
                   (pairs (xdg-open-with--disambiguate-desktop-entries entries)))
              (should (= (length entries) 2))
              (should (equal (mapcar #'car pairs)
                             '("GIMP (gimp)" "GIMP (org.gimp.GIMP)"))))
            (let* ((xdg-open-with-ignore-no-display nil)
                   (entries (xdg-open-with--desktop-apps-for-mime "image/png")))
              (should (= (length entries) 5)))))
      (delete-directory dir t))))

;;; MIME detection and grouping

(ert-deftest xdg-open-with-mime-and-grouping ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let ((img1 (expand-file-name "a.png" dir))
              (pdf1 (expand-file-name "b.pdf" dir))
              (img2 (expand-file-name "c.png" dir)))
          (dolist (f (list img1 pdf1 img2))
            (with-temp-file f (insert "x")))
          (let ((xdg-open-with-mime-detector
                 (lambda (path)
                   (pcase (file-name-extension path)
                     ("png" "image/png")
                     ("pdf" "application/pdf")))))
            (should (equal (xdg-open-with-mime-type dir) "inode/directory"))
            (should (equal (xdg-open-with-group-files (list img1 pdf1 img2 dir))
                           `(("image/png" ,img1 ,img2)
                             ("application/pdf" ,pdf1)
                             ("inode/directory" ,dir))))))
      (delete-directory dir t))))

;;; Favorites and dynamic args

(ert-deftest xdg-open-with-favorites-and-dynamic-args ()
  (let ((xdg-open-with-favorites
         '(("^image/"
            (:label "feh" :command ("feh" "--auto-zoom")
             :dynamic-args (lambda () '("--geometry" "800x600"))))
           ("image/png"
            (:label "gimp" :command "gimp" :can-multi t)))))
    (let ((specs (xdg-open-with--favorites-for-mime "image/png")))
      (should (equal (mapcar (lambda (s) (plist-get s :label)) specs)
                     '("feh" "gimp")))
      ;; Dynamic args must preserve exact order (not reversed).
      (pcase-let ((`(,multi . ,cmds)
                   (xdg-open-with--favorite-commands (nth 0 specs) '("/tmp/a.png"))))
        (should-not multi)
        (should (equal cmds '(("feh" "--auto-zoom" "--geometry" "800x600" "/tmp/a.png")))))
      (pcase-let ((`(,multi . ,cmds)
                   (xdg-open-with--favorite-commands
                    (nth 1 specs) '("/tmp/a.png" "/tmp/b.png"))))
        (should multi)
        (should (equal cmds '(("gimp" "/tmp/a.png" "/tmp/b.png"))))))))

;;; Terminal wrapping, working directory, and confirmation

(ert-deftest xdg-open-with-terminal-and-workdir ()
  (let* ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t)))
         (xdg-open-with-terminal-command '("alacritty" "-e"))
         (entry (list :name "Neovim"
                      :exec "nvim %F"
                      :terminal t
                      :working-dir dir))
         launched)
    (unwind-protect
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest kwargs)
                     (push (list :cmd (plist-get kwargs :command)
                                 :dir default-directory)
                           launched))))
          (xdg-open-with--launch-desktop entry '("/tmp/a.txt" "/tmp/b.txt"))
          (should (= (length launched) 1))
          (should (equal (plist-get (car launched) :cmd)
                         '("alacritty" "-e" "nvim" "/tmp/a.txt" "/tmp/b.txt")))
          (should (equal (plist-get (car launched) :dir) dir)))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-confirm-threshold ()
  (let ((xdg-open-with-confirm-threshold 3)
        (asked nil))
    ;; Multi-file app never prompts.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) t)))
      (xdg-open-with--confirm-many "gimp" 5 t)
      (should-not asked))
    ;; Single-file app below threshold does not prompt.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) t)))
      (xdg-open-with--confirm-many "zathura" 2 nil)
      (should-not asked))
    ;; Single-file app at threshold prompts and aborts on nil.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) nil)))
      (should-error (xdg-open-with--confirm-many "zathura" 3 nil)
                    :type 'user-error)
      (should asked))))

;;; Target resolution and parent-directory command

(ert-deftest xdg-open-with-target-resolution ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let ((f1 (expand-file-name "one.txt" dir))
              (f2 (expand-file-name "two.txt" dir))
              opened)
          (with-temp-file f1 (insert "1"))
          (with-temp-file f2 (insert "2"))
          ;; Non-file buffer without arg errors cleanly instead of crashing on (nil).
          (with-temp-buffer
            (should-error (xdg-open-with--resolve-files nil) :type 'user-error))
          ;; Missing file errors cleanly.
          (should-error (xdg-open-with--resolve-files (expand-file-name "nope" dir))
                        :type 'user-error)
          ;; Remote TRAMP file errors cleanly.
          (cl-letf (((symbol-function 'file-remote-p) (lambda (_) t)))
            (should-error (xdg-open-with--resolve-files f1) :type 'user-error))
          ;; Parent directory deduplicates files from the same directory.
          (cl-letf (((symbol-function 'xdg-open-with)
                     (lambda (dirs) (setq opened dirs))))
            (xdg-open-with-parent-directory (list f1 f2))
            (should (equal opened (list dir)))))
      (delete-directory dir t))))

;;; End-to-end menu flows

(ert-deftest xdg-open-with-unified-and-two-step-flows ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let* ((file (expand-file-name "pic.png" dir))
               (desk (xdg-open-with-test--write-desktop
                      dir "gwenview.desktop"
                      '("Name=Gwenview" "Comment=Image Viewer" "Exec=gwenview %U")))
               (xdg-open-with-favorites
                '(("^image/" (:label "feh" :command ("feh" "--auto-zoom")))))
               (xdg-open-with-history nil)
               (xdg-open-with-mime-detector (lambda (_) "image/png"))
               spawned)
          (with-temp-file file (insert "png"))
          (cl-letf (((symbol-function 'xdg-mime-apps) (lambda (_) (list desk)))
                    ((symbol-function 'xdg-open-with--spawn)
                     (lambda (cmd &optional _term _wd) (push cmd spawned))))
            ;; Unified flow: pick favorite directly.
            (let ((xdg-open-with-menu-style 'unified))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "feh")))
                (xdg-open-with file)
                (should (equal spawned `(("feh" "--auto-zoom" ,file))))))
            ;; Unified flow: pick Default directly.
            (setq spawned nil)
            (let ((xdg-open-with-menu-style 'unified))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) "Default (Gwenview)")))
                (xdg-open-with file)
                (should (equal spawned
                               `(("gwenview" ,(xdg-open-with--file-to-uri file)))))))
            ;; Two-step flow: Choose application... -> Gwenview.
            (setq spawned nil)
            (let ((xdg-open-with-menu-style 'two-step)
                  (answers '("Choose application..." "Gwenview")))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) (pop answers))))
                (xdg-open-with file)
                (should (equal spawned
                               `(("gwenview" ,(xdg-open-with--file-to-uri file)))))))
            ;; Custom command with %F placeholder.
            (setq spawned nil)
            (let ((xdg-open-with-menu-style 'unified))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) "Custom command..."))
                        ((symbol-function 'read-shell-command)
                         (lambda (&rest _) "imv -r %F --end")))
                (xdg-open-with file)
                (should (equal spawned `(("imv" "-r" ,file "--end"))))))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-default-uses-filtered-handlers ()
  (let* ((dir (make-temp-file "xdg-open-with-" t))
         (xdg-open-with-history nil)
         (xdg-open-with-favorites nil)
         (xdg-open-with-ignore-no-display t)
         (xdg-open-with-follow-mime-subclasses nil)
         (xdg-open-with-mime-detector (lambda (_) "text/plain"))
         (queries 0)
         launched)
    (unwind-protect
        (let* ((hidden (xdg-open-with-test--write-desktop
                        dir "hidden.desktop" '("Name=Hidden" "Exec=hidden" "Hidden=true")))
               (missing (xdg-open-with-test--write-desktop
                         dir "missing.desktop" '("Name=Missing" "Exec=missing" "TryExec=missing")))
               (empty (xdg-open-with-test--write-desktop
                       dir "empty.desktop" '("Name=Empty" "Exec=")))
               (valid (xdg-open-with-test--write-desktop
                       dir "valid.desktop" '("Name=Valid" "Exec=valid %f")))
               (apps (list hidden missing empty valid)))
          (cl-letf (((symbol-function 'xdg-mime-apps)
                     (lambda (_) (cl-incf queries) apps))
                    ((symbol-function 'executable-find)
                     (lambda (app) (and (equal app "xdg-open") "/bin/xdg-open")))
                    ((symbol-function 'xdg-open-with--spawn)
                     (lambda (cmd &rest _) (push cmd launched)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt coll &rest _) (car (all-completions "" coll)))))
            (xdg-open-with valid)
            (should (equal launched (list (list "valid" valid))))
            (should (= queries 1))
            (setq apps (list missing hidden empty))
            (xdg-open-with valid)
            (should (equal (car launched) (list "xdg-open" valid)))
            (should (= queries 2))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-remembers-desktop-in-both-menus ()
  (let ((dir (make-temp-file "xdg-open-with-" t))
        (xdg-open-with-favorites '(("text/plain" (:label "Editor" :command "favorite"))))
        (xdg-open-with-remember-last t)
        (xdg-open-with-follow-mime-subclasses nil)
        (xdg-open-with-mime-detector (lambda (_) "text/plain")))
    (unwind-protect
        (let ((desk (xdg-open-with-test--write-desktop
                     dir "writer.desktop" '("Name=Editor" "Exec=writer %f"))))
          (cl-letf (((symbol-function 'xdg-mime-apps) (lambda (_) (list desk))))
            (dolist (style '(unified two-step))
              (let ((xdg-open-with-menu-style style)
                    (xdg-open-with-history '(("text/plain" . "Editor")))
                    (answers (if (eq style 'two-step)
                                 '("Choose application..." "Editor" nil)
                               '("Editor (writer)" nil)))
                    launched)
                (cl-letf (((symbol-function 'xdg-open-with--spawn)
                           (lambda (cmd &rest _) (push cmd launched)))
                          ((symbol-function 'completing-read)
                           (lambda (_prompt coll _pred _rm _init _hist def)
                             (let ((labels (all-completions "" coll))
                                   (answer (pop answers)))
                               (if answer
                                   (progn
                                     ;; Ambiguous legacy history must not select a favorite.
                                     (should-not def)
                                     (should (member answer labels))
                                     answer)
                                 (should (equal def (car labels)))
                                 (should (member "Editor" labels))
                                 (when (eq style 'two-step)
                                   (should (member "Choose application..." labels)))
                                 def)))))
                  (xdg-open-with desk)
                  (xdg-open-with desk)
                  (should-not answers)
                  (should (equal launched (make-list 2 (list "writer" desk)))))))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-two-step-reuses-app-after-rename ()
  (let ((dir (make-temp-file "xdg-open-with-" t))
        (xdg-open-with-history nil)
        (xdg-open-with-favorites nil)
        (xdg-open-with-remember-last t)
        (xdg-open-with-follow-mime-subclasses nil)
        (xdg-open-with-menu-style 'two-step)
        (xdg-open-with-mime-detector (lambda (_) "text/plain"))
        (answers '("Choose application..." "Old"))
        launched)
    (unwind-protect
        (let ((entry (list :name "Old" :id "writer" :exec "writer %f")))
          (cl-letf (((symbol-function 'xdg-open-with--desktop-apps-for-mime)
                     (lambda (_) (list entry)))
                    ((symbol-function 'xdg-mime-apps) #'ignore)
                    ((symbol-function 'xdg-open-with--spawn)
                     (lambda (cmd &rest _) (push cmd launched)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt coll _pred _rm _init _hist def)
                       (if answers (pop answers)
                         (should (equal def "New"))
                         (should (equal def (car (all-completions "" coll))))
                         def))))
            (let ((file (expand-file-name "test.txt" dir)))
              (with-temp-file file (insert "test"))
              (xdg-open-with file)
              (setf (plist-get entry :name) "New")
              (xdg-open-with file)
              (should (equal launched (make-list 2 (list "writer" file)))))))
      (delete-directory dir t))))

;;; MIME subclass inheritance, no-XDG clarity, and history memory

(ert-deftest xdg-open-with-mime-subclass-inheritance ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let* ((mime-dir (expand-file-name "mime" dir))
               (apps-dir (expand-file-name "applications" dir))
               (editor nil)
               (xdg-open-with--subclasses-cache nil)
               (xdg-open-with-follow-mime-subclasses t))
          (make-directory mime-dir t)
          (make-directory apps-dir t)
          (with-temp-file (expand-file-name "subclasses" mime-dir)
            (insert "text/org text/plain\n"
                    "application/json text/javascript\n"
                    "text/javascript text/plain\n"))
          (setq editor (xdg-open-with-test--write-desktop
                        apps-dir "editor.desktop"
                        '("Name=Editor" "Comment=Text Editor" "Exec=editor %F")))
          (cl-letf (((symbol-function 'xdg-data-home) (lambda () dir))
                    ((symbol-function 'xdg-data-dirs) (lambda () nil))
                    ((symbol-function 'xdg-mime-apps)
                     (lambda (m) (when (equal m "text/plain") (list editor)))))
            ;; Ancestry walks multi-hop subclasses.
            (should (equal (xdg-open-with--mime-ancestry "text/org")
                           '("text/org" "text/plain")))
            (should (equal (xdg-open-with--mime-ancestry "application/json")
                           '("application/json" "text/javascript" "text/plain")))
            ;; Implicit text/* -> text/plain even when not listed in subclasses.
            (should (equal (xdg-open-with--mime-ancestry "text/x-custom")
                           '("text/x-custom" "text/plain")))
            ;; text/org inherits Editor and default handler from text/plain.
            (let* ((entries (xdg-open-with--desktop-apps-for-mime "text/org"))
                   (menu (xdg-open-with--make-candidates "text/org" nil entries)))
              (should (= (length entries) 1))
              (should (equal (plist-get (car entries) :name) "Editor"))
              (should (equal (plist-get (car menu) :label) "Default (Editor)")))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-no-xdg-apps-feedback ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t)))
        (xdg-open-with-favorites nil)
        (xdg-open-with-history nil)
        (xdg-open-with-follow-mime-subclasses nil)
        (xdg-open-with-mime-detector (lambda (_) "application/x-unknown-bin"))
        seen-prompt seen-labels)
    (unwind-protect
        (let ((file (expand-file-name "blob.bin" dir)))
          (with-temp-file file (insert "bin"))
          (cl-letf (((symbol-function 'xdg-mime-apps) (lambda (_) nil))
                    ((symbol-function 'xdg-open-with--run-stdout) (lambda (&rest _) nil))
                    ((symbol-function 'executable-find) (lambda (_) "/usr/bin/xdg-open"))
                    ((symbol-function 'xdg-open-with--spawn) #'ignore)
                    ((symbol-function 'completing-read)
                     (lambda (prompt coll &rest _)
                       (setq seen-prompt prompt
                             seen-labels (all-completions "" coll))
                       "Default (xdg-open fallback)")))
            (xdg-open-with file)
            (should (string-search "(no XDG apps)" seen-prompt))
            (should (member "Default (xdg-open fallback)" seen-labels))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-remembers-last-choice ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t)))
        (xdg-open-with-favorites
         '(("^image/"
            (:label "gimp" :command "gimp" :can-multi t)
            (:label "feh-fit" :command "feh-fit"))
           ("application/pdf"
            (:label "zathura" :command "zathura"))))
        (xdg-open-with-remember-last t)
        (xdg-open-with-history nil)
        (xdg-open-with-follow-mime-subclasses nil)
        seen-labels seen-default)
    (unwind-protect
        (let ((jpg (expand-file-name "a.jpg" dir))
              (png (expand-file-name "b.png" dir))
              (pdf (expand-file-name "c.pdf" dir)))
          (dolist (f (list jpg png pdf))
            (with-temp-file f (insert "x")))
          (let ((xdg-open-with-mime-detector
                 (lambda (p)
                   (pcase (file-name-extension p)
                     ("jpg" "image/jpeg")
                     ("png" "image/png")
                     ("pdf" "application/pdf")))))
            (cl-letf (((symbol-function 'xdg-mime-apps) (lambda (_) nil))
                      ((symbol-function 'xdg-open-with--run-stdout) (lambda (&rest _) nil))
                      ((symbol-function 'xdg-open-with--spawn) #'ignore))
              ;; First call on jpg: user picks feh-fit (second favorite).
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p coll _pred _rm _init _hist def)
                           (setq seen-labels (all-completions "" coll)
                                 seen-default def)
                           "feh-fit")))
                (xdg-open-with jpg)
                (should (equal (car seen-labels) "gimp"))
                (should-not seen-default))
              ;; Next call on png (same image/ family): feh-fit is promoted first + default.
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p coll _pred _rm _init _hist def)
                           (setq seen-labels (all-completions "" coll)
                                 seen-default def)
                           (or def (car seen-labels)))))
                (xdg-open-with png)
                (should (equal (car seen-labels) "feh-fit"))
                (should (equal seen-default "feh-fit")))
              ;; Unrelated MIME type (pdf) is unaffected by image/ history.
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p coll _pred _rm _init _hist def)
                           (setq seen-labels (all-completions "" coll)
                                 seen-default def)
                           "zathura")))
                (xdg-open-with pdf)
                (should (equal (car seen-labels) "zathura"))
                (should-not seen-default)))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-globs2-detection-and-ties ()
  (let ((dir (file-name-as-directory (make-temp-file "xdg-open-with-" t))))
    (unwind-protect
        (let ((mime-dir (expand-file-name "mime" dir))
              (xdg-open-with--globs-cache nil))
          (make-directory mime-dir t)
          (with-temp-file (expand-file-name "globs2" mime-dir)
            (insert "# comment\n"
                    "50:text/org:*.org\n"
                    "50:image/png:*.png\n"
                    "40:image/apng:*.png\n"
                    "50:application/x-compressed-tar:*.tar.gz\n"
                    "50:application/gzip:*.gz\n"
                    "50:video/mp2t:*.ts\n"
                    "50:text/vnd.trolltech.linguist:*.ts\n"))
          (cl-letf (((symbol-function 'xdg-data-home) (lambda () dir))
                    ((symbol-function 'xdg-data-dirs) (lambda () nil)))
            ;; Highest weight strictly wins (50 > 40).
            (should (equal (xdg-open-with--glob-mime "/tmp/pic.PNG") "image/png"))
            (should (equal (xdg-open-with--glob-mime "/tmp/notes.org") "text/org"))
            ;; Compound extension beats simple extension.
            (should (equal (xdg-open-with--glob-mime "/tmp/pkg.tar.gz")
                           "application/x-compressed-tar"))
            ;; Weight tie (50 vs 50) returns nil so content sniffing runs.
            (should-not (xdg-open-with--glob-mime "/tmp/app.ts"))
            ;; Extensionless file returns nil.
            (should-not (xdg-open-with--glob-mime "/tmp/Makefile"))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-globs-case-and-compound-suffixes ()
  (let ((dir (make-temp-file "xdg-open-with-" t))
        (xdg-open-with--globs-cache nil))
    (unwind-protect
        (cl-letf (((symbol-function 'xdg-data-home) (lambda () dir))
                  ((symbol-function 'xdg-data-dirs) (lambda () nil)))
          (make-directory (expand-file-name "mime" dir))
          (with-temp-file (expand-file-name "mime/globs2" dir)
            (insert "50:application/gzip:*.gz\n"
                    "50:application/x-compressed-tar:*.tar.gz\n"
                    "50:text/x-c++src:*.C:cs\n"
                    "50:text/x-csrc:*.c:cs\n"
                    "50:application/one:*.a.gz\n"
                    "50:application/two:*.a.gz\n"))
          (should (equal (xdg-open-with--glob-mime "pkg.1.0.tar.gz")
                         "application/x-compressed-tar"))
          (should-not (xdg-open-with--glob-mime "pkg.1.a.gz"))
          (should (equal (xdg-open-with--glob-mime "test.C") "text/x-c++src"))
          (should (equal (xdg-open-with--glob-mime "test.c") "text/x-csrc")))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-reloads-changed-mime-data ()
  (let ((dir (make-temp-file "xdg-open-with-" t))
        (xdg-open-with--globs-cache nil)
        (xdg-open-with--subclasses-cache nil)
        (xdg-open-with-follow-mime-subclasses t))
    (unwind-protect
        (cl-letf (((symbol-function 'xdg-data-home) (lambda () dir))
                  ((symbol-function 'xdg-data-dirs) (lambda () nil)))
          (make-directory (expand-file-name "mime" dir))
          (should-not (xdg-open-with--glob-mime "file.ext"))
          (should (equal (xdg-open-with--mime-ancestry "application/ext")
                         '("application/ext")))
          (with-temp-file (expand-file-name "mime/globs2" dir)
            (insert "50:application/ext:*.ext\n"))
          (with-temp-file (expand-file-name "mime/subclasses" dir)
            (insert "application/ext text/plain\n"))
          (should (equal (xdg-open-with--glob-mime "file.ext") "application/ext"))
          (should (equal (xdg-open-with--mime-ancestry "application/ext")
                         '("application/ext" "text/plain")))
          ;; Replacing the database can preserve both size and timestamp.
          (let ((old (expand-file-name "mime/globs2" dir))
                (new (expand-file-name "mime/globs2.new" dir)))
            (with-temp-file new (insert "50:application/new:*.ext\n"))
            (set-file-times new (file-attribute-modification-time (file-attributes old)))
            (rename-file new old t)
            (should (equal (xdg-open-with--glob-mime "file.ext") "application/new"))))
      (delete-directory dir t))))

(ert-deftest xdg-open-with-clear-cache-keeps-history ()
  (let ((xdg-open-with--globs-cache '(old))
        (xdg-open-with--subclasses-cache '(old))
        (xdg-open-with--desktop-cache (make-hash-table))
        (xdg-open-with-history '(("image/png" . "Viewer")))
        (xdg-mime-table '(old)))
    (puthash 'old t xdg-open-with--desktop-cache)
    (xdg-open-with-clear-cache)
    (should-not xdg-open-with--globs-cache)
    (should-not xdg-open-with--subclasses-cache)
    (should (zerop (hash-table-count xdg-open-with--desktop-cache)))
    (should-not xdg-mime-table)
    (should (equal xdg-open-with-history '(("image/png" . "Viewer"))))))

(ert-deftest xdg-open-with-history-distinguishes-favorite-commands ()
  (let* ((xdg-open-with-remember-last t)
         (xdg-open-with-history '(("text/plain" . "Writer")))
         (a '(:label "Writer" :command ("writer" "--one")))
         (b '(:label "Writer" :command ("writer" "--two")))
         (first (xdg-open-with--make-candidates "text/plain" (list b) nil))
         (both (xdg-open-with--make-candidates "text/plain" (list a b) nil)))
    (should (eq (xdg-open-with--last-choice "text/plain" first) (car first)))
    (should-not (xdg-open-with--last-choice "text/plain" both))
    (xdg-open-with--record-choice "text/plain" (car first))
    (should (eq (xdg-open-with--last-choice "text/plain" both) (cadr both)))
    (should-not (string-search "--two" (prin1-to-string xdg-open-with-history)))))

(ert-deftest xdg-open-with-batch-preserves-order-and-duplicates ()
  (let ((xdg-open-with-mime-detector 'auto)
        (calls 0))
    (cl-letf (((symbol-function 'xdg-open-with--run-stdout) #'ignore)
              ((symbol-function 'executable-find) (lambda (_) "/bin/file"))
              ((symbol-function 'call-process)
               (lambda (_program _in _out _display &rest args)
                 (cl-incf calls)
                 (should (equal (nthcdr 3 args)
                                (mapcar #'expand-file-name '("one" "two" "one" "three"))))
                 (insert "text/plain\nimage/png\ntext/plain\nimage/png\n")
                 0)))
      (should (equal (xdg-open-with-group-files '("one" "two" "one" "three"))
                     '(("text/plain" "one" "one") ("image/png" "two" "three"))))
      (should (= calls 1)))))

(provide 'xdg-open-with-test)
;;; xdg-open-with-test.el ends here
