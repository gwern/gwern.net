;;; arbtt-frame-title-test.el --- ERT checks for markdown.el frame titles -*- lexical-binding: t; -*-
;; Use emacs -Q --batch -l arbtt-frame-title-test.el -f ert-run-tests-batch-and-exit
(unless noninteractive (error "Run these tests only in a fresh batch Emacs"))
(require 'ert)
(defconst arbtt-test-stock (default-value 'frame-title-format))
(load-file (expand-file-name (or (getenv "ARBTT_MARKDOWN_EL") "../markdown.el")
                             (file-name-directory load-file-name)))
(defconst arbtt-test-installed (default-value 'frame-title-format))

(ert-deftest arbtt-title-on-stock-emacs ()
  (should (equal arbtt-test-installed
                 '(buffer-file-name "%f" (:eval (gwern-nonfile-frame-title)))))
  (gwern-maybe-set-frame-title)
  (should (eq arbtt-test-installed (default-value 'frame-title-format))))

(ert-deftest arbtt-title-non-file ()
  (with-temp-buffer
    (rename-buffer "a private note")
    (fundamental-mode)
    (should (equal "Emacs [fundamental-mode]" (gwern-nonfile-frame-title)))
    (setq major-mode 'dired-mode)
    (should (equal "Emacs [dired-mode]" (gwern-nonfile-frame-title)))))

(ert-deftest arbtt-title-unusual-mode-name ()
  (with-temp-buffer
    (setq major-mode (intern "bad%f\n]"))
    (should (equal "Emacs [buffer]" (gwern-nonfile-frame-title)))))

(ert-deftest arbtt-title-special-buffers ()
  (with-current-buffer "*scratch*"
    (should (equal "Emacs [scratch empty]" (gwern-nonfile-frame-title))))
  (with-current-buffer (window-buffer (minibuffer-window))
    (should (equal "Emacs [minibuffer]" (gwern-nonfile-frame-title)))))

(ert-deftest arbtt-title-respects-overrides ()
  (dolist (title '(nil "%f" "%b" "My title" (:eval my-title)))
    (let ((frame-title-format title))
      (gwern-maybe-set-frame-title)
      (should (equal (default-value 'frame-title-format) title)))))

(ert-deftest arbtt-title-respects-custom ()
  (dolist (prop '(customized-value saved-value theme-value))
    (let ((frame-title-format arbtt-test-stock)
          (prior (get 'frame-title-format prop)))
      (unwind-protect
          (progn
            (put 'frame-title-format prop (list arbtt-test-stock))
            (gwern-maybe-set-frame-title)
            (should (equal (default-value 'frame-title-format) arbtt-test-stock)))
        (put 'frame-title-format prop prior)))))

(ert-deftest arbtt-title-local-and-later-overrides ()
  (let ((frame-title-format arbtt-test-stock))
    (with-temp-buffer
      (setq-local frame-title-format "Local")
      (gwern-maybe-set-frame-title)
      (should (equal frame-title-format "Local"))
      (should (equal (default-value 'frame-title-format) arbtt-test-installed)))
    (setq-default frame-title-format "Later")
    (gwern-maybe-set-frame-title)
    (should (equal (default-value 'frame-title-format) "Later"))))

(defmacro gwern-test-scratch (&rest body)
  "Use only in a separate test Emacs, never in the user's running session."
  (declare (indent 0))
  `(with-current-buffer (get-buffer-create "*scratch*")
     (fundamental-mode)
     (gwern-scratch--watch)
     (erase-buffer)
     (setq gwern-scratch--last-edit nil)
     (unwind-protect (progn ,@body)
       (when (timerp gwern-scratch--timer)
         (cancel-timer gwern-scratch--timer))
       (setq gwern-scratch--timer nil))))

(ert-deftest gwern-scratch-blank-and-lines ()
  (gwern-test-scratch
    (insert " \n \t\r\n")
    (should (equal (gwern-nonfile-frame-title) "Emacs [scratch empty]"))
    (insert " first line   \nsecret second line")
    (let ((pos (point)))
      (should (equal (gwern-nonfile-frame-title) "Emacs [scratch edited] first line"))
      (should (= (point) pos)))
    (erase-buffer)
    (should (equal (gwern-nonfile-frame-title) "Emacs [scratch empty]"))))

(ert-deftest gwern-scratch-character-limit ()
  (gwern-test-scratch
    (insert (make-string 61 ?猫) "extra text")
    (let ((gwern-scratch-title-excerpt-length 200))
      (should (equal (gwern-nonfile-frame-title)
                     (concat "Emacs [scratch edited] " (make-string 60 ?猫)))))
    (let ((gwern-scratch-title-excerpt-length 0))
      (should (equal (gwern-nonfile-frame-title) "Emacs [scratch edited]")))))

(ert-deftest gwern-scratch-literal-percent-and-controls ()
  (gwern-test-scratch
    (insert (propertize "10% %b %f\tA\u202eB\u2028hidden" 'face 'bold))
    (let ((name (gwern-nonfile-frame-title)))
      (should (equal name "Emacs [scratch edited] 10%% %%b %%f A B"))
      (should-not (text-properties-at 25 name)))))

(ert-deftest gwern-scratch-age-and-redisplay ()
  (gwern-test-scratch
    (insert "notes")
    (let ((timer gwern-scratch--timer))
      (should (timerp timer))
      (insert " again")
      (should (eq timer gwern-scratch--timer))
      (cancel-timer timer))
    (setq gwern-scratch--last-edit (- (float-time) 61))
    (gwern-scratch--expire (current-buffer))
    (should-not gwern-scratch--timer)
    (should (equal (gwern-nonfile-frame-title) "Emacs [scratch text] notes again"))
    (insert "!")
    (should (equal (gwern-nonfile-frame-title) "Emacs [scratch edited] notes again!"))))

(ert-deftest gwern-scratch-no-false-edits ()
  (gwern-test-scratch
    (insert "content")
    (setq gwern-scratch--last-edit nil)
    (goto-char 1)
    (put-text-property 1 2 'face 'italic)
    (should-not gwern-scratch--last-edit)
    (should (equal (gwern-nonfile-frame-title) "Emacs [scratch text] content"))))

(ert-deftest gwern-scratch-hooks-local ()
  (gwern-test-scratch
    (text-mode)
    (should (memq #'gwern-scratch--changed after-change-functions))
    (with-temp-buffer
      (text-mode)
      (insert "unrelated data")
      (should-not (memq #'gwern-scratch--changed after-change-functions))
      (should-not (string-match-p "unrelated" (gwern-nonfile-frame-title))))))

(ert-deftest gwern-scratch-icon-overrides ()
  (let ((frame-title-format arbtt-test-installed)
        (icon-title-format "user icon"))
    (gwern-maybe-set-frame-title)
    (should (equal icon-title-format "user icon")))
  (let ((frame-title-format "%f")
        (icon-title-format arbtt-test-stock))
    (gwern-maybe-set-frame-title)
    (should (equal icon-title-format arbtt-test-stock)))
  (let ((frame-title-format arbtt-test-installed)
        (icon-title-format arbtt-test-stock))
    (gwern-maybe-set-frame-title)
    (should (equal icon-title-format arbtt-test-installed))))
