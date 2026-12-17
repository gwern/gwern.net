;;; markdown-test.el --- Regression tests for gwern.net editing -*- lexical-binding: t; -*-

;; Load build/markdown.el before this file and run ert-run-tests-batch-and-exit.
;; No annotation service, real document or interactive answer is required.
(require 'ert)
(require 'cl-lib)

(ert-deftest gwern-replacement-boundaries ()
  (with-temp-buffer
    (insert "a a a outside")
    (replace-regexp-auto "a" "long" nil 1 6)
    (should (equal (buffer-string) "long long long outside"))
    (replace-regexp-auto "long" "x" nil 1 15)
    (should (equal (buffer-string) "x x x outside")))
  (with-temp-buffer
    (insert "ab")
    (replace-regexp-auto "" "-")
    (should (equal (buffer-string) "-a-b-"))))

(ert-deftest gwern-decline-adjacent-and-last ()
  (with-temp-buffer
    (insert "xx")
    (let ((answers '(?n ?y ?n)))
      (cl-letf (((symbol-function 'read-char-choice)
                 (lambda (&rest _) (pop answers))))
        (query-replace-regexp-once "x" "y")
        (should (equal (buffer-string) "xy"))
        (query-replace-regexp-once "y" "z")
        (should-not answers)
        (should (equal (buffer-string) "xy"))))))

(ert-deftest gwern-punctuation-explicit-only ()
  (with-temp-buffer
    (setq buffer-file-name "sample.md")
    (markdown-mode)
    (should-not (memq 'de-unicode before-save-hook))
    (insert "A—B…")
    (de-unicode)
    (should (equal (buffer-string) "A---B..."))))

(ert-deftest gwern-format-literal-rules-and-selection ()
  (with-temp-buffer
    (insert "Outside—García Ca2+ ")
    (set-mark (point))
    (insert "García ì Ca2+ Ca2 Ca22 Na+ K+ https://doiXorg/ et alX,")
    (save-excursion (insert " end…"))
    (let ((transient-mark-mode t) (mark-active t)
          (expected "García ì Ca<sup>2</sup>⁺ Ca2 Ca22 Na⁺ K⁺ https://doiXorg/ et alX,")
          (seen nil))
      (cl-letf (((symbol-function 'query-replace)
                 (lambda (from to &rest _)
                   (should (stringp to))
                   (when (equal from "n~total~") (setq seen to))))
                ((symbol-function 'query-replace-regexp) #'ignore)
                ((symbol-function 'pdf-fix-spaced-words) #'ignore)
                ((symbol-function 'query-inflation-adjust) #'ignore)
                ((symbol-function 'ispell-region)
                 (lambda (a b &rest _)
                   (should (equal (buffer-substring-no-properties a b) expected))))
                ((symbol-function 'getLinkSuggestions) #'ignore)
                ((symbol-function 'langtool-check) #'ignore)
                ((symbol-function 'langtool-correct-buffer) (lambda () (interactive))))
        (fmt)
        (should (equal seen "<em>n</em><sub>total</sub>"))
        (should (equal (buffer-string)
                       (concat "Outside—García Ca2+ " expected " end…")))))))

(ert-deftest gwern-newline-pass-respects-region ()
  (with-temp-buffer
    (insert "Before. Sentence\n\n")
    (set-mark (point))
    (insert "one\ntwo\n3\nfour. Five")
    (save-excursion (insert "\n\nAfter. Sentence"))
    (let ((current-prefix-arg '(4)))
      (call-interactively #'markdown-remove-newlines-in-paragraphs))
    (should (equal (buffer-string)
                   "Before. Sentence\n\none two\n3\nfour.\nFive\n\nAfter. Sentence"))))

(ert-deftest gwern-filter-rejects-failure-and-empty-stdout ()
  (dolist (example '((2 "diagnostics\n\nmore details that look long enough")
                     (0 "") (0 " \n") ("killed" "partial")))
    (cl-letf (((symbol-function 'call-process-region)
               (lambda (&rest _)
                 (erase-buffer)
                 (insert (cadr example))
                 (car example))))
      (with-temp-buffer
        (insert "hy-\nphen.  ")
        (clean-pdf-text)
        (should (equal (buffer-string) "hy-\nphen.  "))
        (markdown-paragraphize)
        (should (equal (buffer-string) "hy-\nphen.  "))))))

(ert-deftest gwern-pdf-replacement-lengths ()
  (with-temp-buffer
    (insert "a-\nb\n\n\npart-\none\n\n\npart-\ntwo\n\n\nx-\ny")
    (cl-letf (((symbol-function 'gwern-filter-text)
               (lambda (_ text)
                 (pcase text ("part-\none" "short")
                        ("part-\ntwo" "a longer paragraph")
                        (_ (ert-fail "Crossed the selected boundary"))))))
      (clean-pdf-text 8 (- (point-max) 7))
      (should (equal (buffer-string)
                     "a-\nb\n\n\nshort\n\n\na longer paragraph\n\n\nx-\ny")))))

(ert-deftest gwern-annotation-markup ()
  (should (equal (gwern-annotation-html
                  (concat "<pre id=\"cb1\"><code>x</code></pre> "
                          "1%3Csup%3Est%3C/sup%3E <p><img src=\"a\" /></p> "
                          "<p><img src=\"b\"> caption</p>"))
                 (concat "<pre><code>x</code></pre> 1st "
                         "<figure><img src=\"a\" /></figure> "
                         "<p><img src=\"b\"> caption</p>"))))

(ert-deftest gwern-annotation-keeps-original ()
  (with-temp-buffer
    (insert "source <!-- --> here  ")
    (let ((output (generate-new-buffer " *test-renderer*")))
      (unwind-protect
          (cl-letf (((symbol-function 'fmt) #'ignore)
                    ((symbol-function 'markdown) (lambda () output))
                    ((symbol-function 'kill-new) #'ignore)
                    ((symbol-function 'ding) #'ignore)
                    ((symbol-function 'my-frame-urgent-hint-set) #'ignore))
            (should-error (markdown-annotation-compile) :type 'user-error)
            (with-current-buffer output (insert "<p> new </p>"))
            (markdown-annotation-compile)
            (should (equal (buffer-string)
                           "source <!-- --> here  \n---\n<p>new</p>")))
        (kill-buffer output)))))

;;; markdown-test.el ends here
