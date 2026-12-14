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
               (xdg-open-with-mime-detector (lambda (_) "image/png"))
               spawned)
          (with-temp-file file (insert "png"))
          (cl-letf (((symbol-function 'xdg-mime-apps) (lambda (_) (list desk)))
                    ((symbol-function 'xdg-open-with--run-stdout)
                     (lambda (&rest _) "gwenview.desktop"))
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

(provide 'xdg-open-with-test)
;;; xdg-open-with-test.el ends here
