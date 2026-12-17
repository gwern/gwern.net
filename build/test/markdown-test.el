;;; markdown-test.el --- Regression tests for gwern.net editing -*- lexical-binding: t; -*-

;; Load build/markdown.el before this file and run ert-run-tests-batch-and-exit.
;; No annotation service, real document or interactive answer is required.
(require 'ert)
(require 'cl-lib)
(require 'jit-lock)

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

(ert-deftest gwern-link-suggestions-selection ()
  (with-temp-buffer
    (insert "outside /skip /ABC ")
    (set-mark (point))
    (insert "skip axb xa.b A.B last")
    (save-excursion (insert " outside"))
    (let ((transient-mark-mode t) (mark-active t) (case-fold-search nil)
          (markdown-rewrites '(("outside" "/no") ("skip" "/skip")
                               ("a.b" "/abc") ("last" "/end"))))
      (cl-letf (((symbol-function 'load-file) #'ignore)
                ((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
        (getLinkSuggestions "unused"))
      ;; Match anchors case-insensitively, URLs with the caller's case setting.
      ;; The first replacement expands the selection before the last match.
      (should (equal (buffer-string)
                     "outside /skip /ABC skip axb xa.b [a.b](/abc) [last](/end) outside")))))

(ert-deftest gwern-link-suggestions-use-current-text ()
  (with-temp-buffer
    (insert "one ONE two")
    (let ((markdown-rewrites '(("one" "/new") ("two" "/new") ("new" "/more")))
          (answers '(?n ?y ?q)) prompts)
      (cl-letf (((symbol-function 'load-file) #'ignore)
                ((symbol-function 'read-char-choice)
                 (lambda (&rest _)
                   (push (match-string 0) prompts)
                   (or (pop answers) (ert-fail "Unexpected prompt")))))
        (getLinkSuggestions "unused"))
      ;; The first accepted link supplies both a duplicate URL and a new anchor.
      (should (equal (nreverse prompts) '("one" "ONE" "new")))
      (should (equal (buffer-string) "one [one](/new) two")))))

(ert-deftest gwern-link-suggestions-flexible-spaces ()
  (with-temp-buffer
    (insert "New   York")
    (let ((search-spaces-regexp "[[:space:]]+")
          (markdown-rewrites '(("New York" "/ny"))))
      (cl-letf (((symbol-function 'load-file) #'ignore)
                ((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
        (getLinkSuggestions "unused"))
      (should (equal (buffer-string) "[New York](/ny)")))))

(ert-deftest gwern-link-generated-database ()
  ;; Use a real generated file, including a replacement with unchanged mtime.
  (let* ((file (make-temp-file "links" nil ".el"))
         (gwern-link--file file) (gwern-link--cache nil)
         (markdown-rewrites nil) (loads 0)
         (load-original (symbol-function 'load-file)))
    (unwind-protect
        (cl-letf (((symbol-function 'load-file)
                   (lambda (name)
                     (when (equal name file) (cl-incf loads))
                     (funcall load-original name)))
                  ((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
          (with-temp-file file
            (insert "(setq markdown-rewrites '((\"alphabet\" \"/one\")))"))
          (with-temp-buffer
            (insert "ALPHABET")
            (getLinkSuggestions file)
            (should (equal (buffer-string) "[alphabet](/one)"))
            (getLinkSuggestions file)
            (should (= loads 1))
            (let ((mtime (file-attribute-modification-time (file-attributes file)))
                  (new (make-temp-file "links" nil ".el")))
              (with-temp-file new
                (insert "(setq markdown-rewrites '((\"alphabet\" \"/two\")))"))
              (set-file-times new mtime)
              (rename-file new file t))
            (erase-buffer)
            (insert "alphabet")
            (getLinkSuggestions file)
            (should (= loads 2))
            (should (equal (buffer-string) "[alphabet](/two)"))
            (delete-file file)
            (should-error (getLinkSuggestions file) :type 'file-error)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest gwern-link-index-follows-edits ()
  (with-temp-buffer
    (insert "outside /already /NEWANCHOR ")
    (set-mark (point))
    (insert (make-string 5000 ?z) " ALPHABET alphabet skip another")
    (save-excursion (insert " outside"))
    (let ((transient-mark-mode t) (mark-active t) (case-fold-search nil)
          (markdown-rewrites '(("outside" "/no") ("alphabet" "/newanchor")
                               ("skip" "/already") ("another" "/newanchor")
                               ("newanchor" "/created")))
          (answers '(?n ?y ?q)) seen)
      (cl-letf (((symbol-function 'gwern-link--load)
                 (lambda (_ table) (gwern-link--fold-rules markdown-rewrites table)))
                ((symbol-function 'read-char-choice)
                 (lambda (&rest _)
                   (push (match-string-no-properties 0) seen)
                   (or (pop answers) (ert-fail "Unexpected question")))))
        (getLinkSuggestions "unused")
        (should (equal (nreverse seen) '("ALPHABET" "alphabet" "newanchor")))
        (should (string-suffix-p " ALPHABET [alphabet](/newanchor) skip another outside"
                                 (buffer-string)))))))

(ert-deftest gwern-link-fold-equivalence ()
  (with-temp-buffer
    (let* ((table (gwern-link--translation))
           (rules '(("ΟΣ" "/a") ("μ" "/b") ("Æther" "/c") ("Foo.Bar123" "/d")))
           (folded (gwern-link--fold-rules rules table))
           (case-fold-search t))
      (insert "ος µ æTHER FooXBar123")
      (let ((text (gwern-link--text (point-min) (point-max) table)))
        (dolist (rule folded)
          (should (eq (not (string-search (car rule) text))
                      (not (buffer-contains-substring (cadr rule))))))))))

(ert-deftest gwern-link-index-windows ()
  ;; Edits at both ends, a deletion joining two words, repeated text and
  ;; a complete replacement.  Every live window must survive the filter.
  (let ((previous "abcXYZdefgh") (width gwern-link--width))
    (let ((index (gwern-link--index previous)))
      (dolist (text '("abcdefgh" "Σabcdefgh" "Σabcdefghi" "Σabcdefghi"
                      "abcabcabc" "abcabc" "abcabcabcabc" "" "another"))
        (gwern-link--index text previous index)
        (dotimes (i (max 0 (1+ (- (length text) width))))
          (should (gethash (substring text i (+ i width)) index)))
        (setq previous text))
      ;; Obsolete windows must never cause a match.
      (with-temp-buffer
        (insert previous)
        (should-not (gwern-link--first "abcdef" previous index (point-min)))))))

(ert-deftest gwern-link-first-boundaries ()
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table))
    (modify-syntax-entry ?- ".")
    (insert "xa-a-a foos")
    ;; The first substring is inside a word and overlaps the valid hit.
    (should (= (gwern-link--first "a-a" (buffer-string) nil 1) 4))
    ;; Neither edge of a selection creates a word boundary.
    (should-not (gwern-link--first "a-a" "a-a" nil 2))
    (should-not (gwern-link--first "foo" "foo" nil 8))
    (modify-syntax-entry ?- "w")
    (should-not (gwern-link--first "a-a" (buffer-string) nil 1))))

(ert-deftest gwern-link-custom-translation ()
  (let* ((table (gwern-link--translation))
         (rules (list '("ABC" "/a") (list (unibyte-string 163) "/b"))))
    ;; The ASCII shortcut must defer to a nonstandard canonical table.
    (aset table ?A ?z)
    (should (equal (caar (gwern-link--fold-rules rules table)) "zbc"))
    (dolist (entry (gwern-link--fold-rules rules table))
      (with-temp-buffer
        (insert (cadr entry))
        (should (equal (car entry) (gwern-link--text (point-min) (point-max) table)))))))

(ert-deftest gwern-link-load-failure ()
  (let ((gc-cons-threshold 30000000)
        (gwern-link--cache '(old)))
    (cl-letf (((symbol-function 'gwern-link--stamp) (lambda (_) '(new)))
              ((symbol-function 'load-file) (lambda (_) (signal 'file-error '("bad rules")))))
      (should-error (gwern-link--load "unused" (gwern-link--translation)) :type 'file-error)
      (should-not gwern-link--cache)
      (should (= gc-cons-threshold 30000000)))))

(ert-deftest gwern-punctuation-cascades-and-region ()
  (with-temp-buffer
    (insert "…")
    (let ((beg (point)))
      (insert "\\u2013 \\u2022\n\n    \\u2018yes\\u2019 ,” ﬁﬂ… —−•\ufeff")
      (save-excursion (insert "…"))
      (save-restriction
        (narrow-to-region beg (point))
        (de-unicode))
      (should (equal (buffer-string) "…-- - 'yes' \", fifl... ---−•…")))))

(ert-deftest gwern-pdf-delimiters-and-skipped-text ()
  (with-temp-buffer
    (insert "untouched-\n\n\n\nfirst-\npart\n\n\nkeep-\nthis—\nhere\n\n\n\n"
            "keep-\nthat---\nend\n\n\nlast-\npart")
    (let (seen)
      (cl-letf (((symbol-function 'gwern-filter-text)
                 (lambda (_ text)
                   (push text seen)
                   (replace-regexp-in-string "-\n" "" text))))
        (clean-pdf-text)
        (should (equal (nreverse seen) '("last-\npart" "\nfirst-\npart")))
        (should (equal (buffer-string)
                       (concat "untouched-\n\n\n\nfirstpart\n\n\nkeep-\nthis—\nhere\n\n\n\n"
                               "keep-\nthat---\nend\n\n\nlastpart")))))))

(ert-deftest gwern-editing-skip-unnecessary-helpers ()
  (with-temp-buffer
    (insert "Already split.\n\nNo prices or broken lines.\n\n\nLast paragraph.")
    (let ((inhibit-message t) (text (buffer-string)))
      (cl-letf (((symbol-function 'gwern-filter-text)
                 (lambda (&rest _) (ert-fail "Unexpected filter")))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (ert-fail "Unexpected year prompt"))))
        (markdown-paragraphize)
        (clean-pdf-text)
        (query-inflation-adjust)
        (should (equal text (buffer-string)))))))

(ert-deftest gwern-inflation-preserves-signs-and-suffixes ()
  (with-temp-buffer
    (insert "$5 ")
    (let ((start (point)) (answers '(?y ?y ?n ?y)) (inhibit-message t))
      (insert "-$3, −$20k $4 $1.25.")
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "2020"))
                ((symbol-function 'read-event)
                 (lambda (&rest _) (or (pop answers) (ert-fail "Extra price")))))
        (save-restriction
          (narrow-to-region start (point-max))
          (query-inflation-adjust))
        (should-not answers)
        (should (equal (buffer-string)
                       "$5 -[$3]($2020), −[$20]($2020)k $4 [$1.25]($2020)."))))))

(ert-deftest gwern-paragraphize-validates-and-respects-narrowing ()
  (with-temp-buffer
    (insert "before single block after")
    (save-restriction
      (narrow-to-region 8 20)
      (dolist (reply '("tiny\n\nx" "single block\n\n" "single\n\nblock"))
        (cl-letf (((symbol-function 'gwern-filter-text)
                   (lambda (program text)
                     (should (equal program "paragraphizer.py"))
                     (should (equal text "single block"))
                     reply)))
          (markdown-paragraphize))))
    (should (equal (buffer-string) "before single\n\nblock after"))))

(ert-deftest gwern-inflation-skip-and-invalid-year ()
  (with-temp-buffer
    (insert "Cost $42.")
    (let ((inhibit-message t))
      (dolist (answer '("q" "2026q" "yesterday" ""))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) answer))
                  ((symbol-function 'query-replace-regexp)
                   (lambda (&rest _) (ert-fail "Unexpected replacement"))))
          (query-inflation-adjust)))
      (should (equal (buffer-string) "Cost $42.")))))

(ert-deftest gwern-punctuation-unibyte ()
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((bytes (apply #'unibyte-string (number-sequence 0 255))))
      (insert bytes " A & B \\u2018yes\\u2019")
      (de-unicode)
      (should (equal (buffer-string) (concat bytes " A & B 'yes'"))))))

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
    (insert "García ì Ca2+ Ca2 Ca22 Na+ K+ https://doiXorg/ et alX, n~total~")
    (save-excursion (insert " end…"))
    (let ((transient-mark-mode t) (mark-active t)
          (expected "García ì Ca<sup>2</sup>⁺ Ca2 Ca22 Na⁺ K⁺ https://doiXorg/ et alX, n~total~")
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
                ((symbol-function 'gwern-langtool--worker) #'ignore)
                ((symbol-function 'gwern-langtool-correct) #'ignore))
        (fmt)
        (should (equal seen "<em>n</em><sub>total</sub>"))
        (should (equal (buffer-string)
                       (concat "Outside—García Ca2+ " expected " end…")))))))

(ert-deftest gwern-langtool-format-selection ()
  ;; Exercise the actual formatter and correction loop, including one accepted
  ;; suggestion.  Only the checker is simulated for this part of the pipeline.
  (skip-unless (featurep 'langtool))
  (with-temp-buffer
    (insert "She are outside.\n")
    (set-mark (point))
    (insert "🙂 She are ready.")
    (save-excursion (insert " She are outside."))
    (let ((transient-mark-mode t) (mark-active t)
          (steps nil) (keys '(?0)))
      (cl-letf (((symbol-function 'gwern-langtool--worker) (lambda () (push 'start steps)))
                ((symbol-function 'gwern-format--rewrites) #'ignore)
                ((symbol-function 'query-inflation-adjust) #'ignore)
                ((symbol-function 'ispell-region) #'ignore)
                ((symbol-function 'getLinkSuggestions)
                 (lambda (_) (goto-char (point-max)) (insert " Now.")))
                ((symbol-function 'gwern-langtool--request)
                 (lambda (text)
                   (should (equal text "🙂 She are ready. Now."))
                   (push 'check steps)
                   [[6 "are" "TEST" "Agreement" ["is"]]]))
                ((symbol-function 'langtool--correction-popup)
                 (lambda (_ options)
                   (should (equal options '("is")))
                   (push 'prompt steps)
                   '((?0 "is"))))
                ((symbol-function 'read-char)
                 (lambda (&rest _) (or (pop keys) (ert-fail "Unexpected prompt")))))
        (fmt)
        (should (equal steps '(prompt check start)))
        (should-not keys)
        (should (equal (buffer-string)
                       "She are outside.\n🙂 She is ready. Now. She are outside."))))))

(ert-deftest gwern-langtool-clean-selection ()
  (skip-unless (featurep 'langtool))
  (with-temp-buffer
    (insert "outside good")
    (langtool--create-overlay nil '(nil nil 7 nil "old" "old" "TEST" nil 0))
    (langtool--create-overlay nil '(nil nil 4 nil "old" "old" "TEST" nil 8))
    (save-restriction
      (narrow-to-region 9 (point-max))
      (cl-letf (((symbol-function 'gwern-langtool--request)
                 (lambda (text) (should (equal text "good")) []))
                ((symbol-function 'langtool-correct-buffer)
                 (lambda () (ert-fail "Unexpected prompt"))))
        (gwern-langtool-correct)))
    (let ((left (langtool--overlays-region (point-min) (point-max))))
      (should (= 1 (length left)))
      (should (= 1 (overlay-start (car left)))))))

(ert-deftest gwern-langtool-reject-bad-results ()
  (skip-unless (featurep 'langtool))
  (with-temp-buffer
    (insert "two words")
    (dolist (bad '([[0 "two" "TEST" "message" []] [4 "wrong" "TEST" "message" []]]
                   [[99 "bad" "TEST" "message" []]]
                   [[0 "two" "TEST" "message" [3]]]))
      (cl-letf (((symbol-function 'gwern-langtool--request) (lambda (_) bad)))
        (should-error (gwern-langtool-correct)))
      (should-not (overlays-in (point-min) (point-max))))
    (cl-letf (((symbol-function 'gwern-langtool--request)
               (lambda (_) (insert "!") [[0 "two" "TEST" "message" []]])))
      (should-error (gwern-langtool-correct) :type 'user-error))
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest gwern-langtool-failed-request-discards-process ()
  (let ((gwern-langtool--process nil))
    (unwind-protect
        (dolist (case '(invalid timeout quit))
          (let ((gwern-langtool-timeout (if (eq case 'timeout) -1 5)))
            (cl-letf (((symbol-function 'gwern-langtool--worker)
                       (lambda ()
                         (setq gwern-langtool--process
                               (make-process :name "test checker" :command '("cat")
                                             :connection-type 'pipe :noquery t)))))
              (if (eq case 'quit)
                  (cl-letf (((symbol-function 'process-send-string)
                             (lambda (&rest _) (signal 'quit nil))))
                    (should (eq 'quit (condition-case nil (gwern-langtool--request "x")
                                        (quit 'quit)))))
                ;; cat echoes a JSON string, not a list of matches.
                (should-error (gwern-langtool--request "x")))
              (should-not gwern-langtool--process))))
      (gwern-langtool-stop))))

;; Run the optional end-to-end test with the local LanguageTool distribution.
;; Keep the default suite independent of Java and the user's installed rules.
(when (getenv "GWERN_TEST_LANGUAGETOOL")
  (ert-deftest gwern-langtool-live-worker ()
    (require 'langtool)
    (let ((gwern-langtool--process nil)
          (gwern-langtool-disabled-file (make-temp-file "test-rules"))
          (langtool-user-arguments nil)
          ;; This normally disabled rule overlaps PERS_PRONOUN_AGREEMENT.
          (langtool-disabled-rules '("HE_VERB_AGR")))
      (unwind-protect
          (with-temp-buffer
            (let* ((text "A smile 🙂. <em>She</em> are happy.\r\nShe are tired.")
                   (reply (gwern-langtool--request text))
                   (worker gwern-langtool--process))
              (insert text)
              (should (= 2 (length reply)))
              (mapc #'gwern-langtool--check reply)
              (should (equal "is" (aref (aref (aref reply 0) 4) 0)))
              (should (equal [] (gwern-langtool--request "A pencil is on the desk.")))
              (should (eq worker gwern-langtool--process))
              ;; A match spanning markup must not offer to replace the tag.
              (let* ((matches (gwern-langtool--request "<em>This</em> are wrong."))
                     (spanning (seq-find (lambda (m) (equal "This</em> are" (aref m 1)))
                                         matches)))
                (should spanning)
                (should (equal [] (aref spanning 4))))
              (with-temp-file gwern-langtool-disabled-file
                (insert "PERS_PRONOUN_AGREEMENT # apply on next check\n"))
              (should (equal [] (gwern-langtool--request text)))
              (should-not (process-live-p worker))
              (delete-process gwern-langtool--process)
              (with-temp-file gwern-langtool-disabled-file (insert "CATEGORY: GRAMMAR\n"))
              (should (equal [] (gwern-langtool--request text)))
              (should (process-live-p gwern-langtool--process))))
        (gwern-langtool-stop)
        (delete-file gwern-langtool-disabled-file)))))

(ert-deftest gwern-format-skip-misses-and-follow-edits ()
  ;; A substitution can create the next match, even at the end of a selection.
  (with-temp-buffer
    (insert "outside x outside")
    (narrow-to-region 9 10)
    (let ((end (copy-marker (point-max) t)) seen)
      (cl-letf (((symbol-function 'query-replace)
                 (lambda (from to _ start stop)
                   (push from seen)
                   (replace-string-in-region from to start stop))))
        (gwern-format--rules '((query "outside" "bad")
                               (query "x" "long phrase")
                               (query "phrase" "word")
                               (query "phrase" "bad"))
                             (point-min) end)
        (should (equal (nreverse seen) '("x" "phrase")))
        (should (= (point) (point-min)))
        (should (= end (point-max)))))
    (widen)
    (should (equal (buffer-string) "outside long word outside"))))

(ert-deftest gwern-format-search-options ()
  (with-temp-buffer
    (insert "foo   BAR a")
    (let ((case-fold-search t) (search-upper-case t) seen)
      (cl-letf (((symbol-function 'query-replace)
                 (lambda (from &rest _) (push from seen)))
                ((symbol-function 'query-replace-regexp)
                 (lambda (from &rest _) (push from seen))))
        (gwern-format--query "bar" "" 1 (point-max))
        ;; Uppercase in the pattern turns off case folding.  The final a
        ;; matches this negated class only with case-sensitive search.
        (gwern-format--query "[^A]$" "" 1 (point-max) t)
        (let ((replace-lax-whitespace t))
          (gwern-format--query "foo BAR" "" 1 (point-max)))
        (let ((replace-regexp-lax-whitespace t))
          (gwern-format--query "foo BAR" "" 1 (point-max) t))
        (let ((replace-char-fold t))
          (gwern-format--query "accent" "" 1 (point-max)))
        (let ((replace-search-function #'ert-fail)
              (replace-re-search-function #'ert-fail))
          (gwern-format--query "custom" "" 1 (point-max))
          (gwern-format--query "custom re" "" 1 (point-max) t))
        (should (equal (nreverse seen)
                       '("bar" "[^A]$" "foo BAR" "foo BAR" "accent" "custom" "custom re")))))))

(ert-deftest gwern-format-emphasis-guard ()
  (with-temp-buffer
    (let* ((rule (seq-find (lambda (r) (equal (nth 3 r) "****"))
                           gwern-format--typography))
           (calls 0))
      (should rule)
      (cl-letf (((symbol-function 'query-replace-regexp)
                 (lambda (&rest _) (cl-incf calls))))
        (insert "a line with ***")
        (gwern-format--rules (list rule) 1 (point-max))
        (should (zerop calls))
        (goto-char (point-max))
        (insert "*")
        (gwern-format--rules (list rule) 1 (point-max))
        (should (= calls 1))))))

(ert-deftest gwern-format-real-queries-and-choices ()
  (with-temp-buffer
    (insert "a a significantly")
    (let ((answers '(?n ?y ?y))
          (inhibit-message t)
          (end (copy-marker (point-max) t)))
      (cl-letf (((symbol-function 'read-event)
                 (lambda (&rest _) (or (pop answers) (ert-fail "Unexpected query"))))
                ((symbol-function 'read-multiple-choice)
                 (lambda (_ choices &rest _) (assq ?2 choices))))
        (gwern-format--query "a " "expanded " 1 end)
        (gwern-format--significance 1 end)
        (should-not answers)
        (should (equal (buffer-string) "a expanded importantly"))))))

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

(ert-deftest gwern-gtx-record-highlighting ()
  ;; Request a range spanning records, including a malformed first record.
  ;; Each should look exactly as it does when fontified independently.
  (let* ((records '("---\n/a\nTitle\nA\n\n\n\n\n<!-- unfinished\n"
                    "---\n/b\nTitle\nB\n\n\n\n\n<!-- multi\n--- more\nline -->\n"
                    "---\n/c\nTitle\nC\n\n\n\n\n<a href=\"/foo\"\n title=\"one > two\">foo</a>"))
         (expected
          (mapconcat
           (lambda (record)
             (with-temp-buffer
               (insert record)
               (gtx-mode)
               (font-lock-set-defaults)
               (font-lock-default-fontify-region (point-min) (point-max) nil)
               (buffer-string)))
           records "")))
    (with-temp-buffer
      (insert (apply #'concat records))
      (gtx-mode)
      (set-buffer-modified-p nil)
      (let ((pos (point)) (tick (buffer-chars-modified-tick)))
        (should (equal (font-lock-fontify-region 2 (1- (point-max)))
                       (cons 'jit-lock-bounds (cons 1 (point-max)))))
        (should (equal-including-properties expected (buffer-string)))
        (should (= (point) pos))
        (should (= (buffer-chars-modified-tick) tick))
        (should-not (buffer-modified-p))))))

(ert-deftest gwern-gtx-fontify-out-of-order ()
  (with-temp-buffer
    (insert "---\n/a\nTitle\nA\n\n\n\n\n<!-- first\ncomment -->\n")
    (let ((second (point)))
      (insert "---\n/b\nTitle\nB\n\n\n\n\n<!-- second\ncomment -->\n<p> (abc)</p>\n")
      (gtx-mode)
      ;; Both display and idle matching should leave the prefix alone.
      (let* ((parse syntax-propertize-function)
             (syntax-propertize-function
              (lambda (start end)
                (should (>= start second))
                (funcall parse start end))))
        (goto-char (point-max))
        (search-backward "comment")
        (font-lock-fontify-region (point) (line-end-position))
        (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))
        (search-forward "(")
        (backward-char)
        (let ((pos (point)))
          (should (equal (funcall show-paren-data-function)
                         (list pos (1+ pos) (+ pos 4) (+ pos 5) nil)))))
      ;; Jumping backwards must still apply the earlier HTML syntax properties.
      (goto-char second)
      (search-backward "comment")
      (font-lock-fontify-region (point) (line-end-position))
      (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))
      (should (nth 4 (syntax-ppss))))))

(ert-deftest gwern-gtx-edit-separator ()
  (with-temp-buffer
    (insert "---\n/a\nTitle\nA\n\n\n\n\n<!-- open\n")
    (let ((separator (point)))
      (insert "---\n/b\nTitle\nB\n\n\n\n\n<em>next</em>\n")
      (gtx-mode)
      (dolist (separate '(t nil t))
        (goto-char (+ separator 3))
        (if separate (unless (eolp) (delete-char 1)) (insert "x"))
        (search-forward "<em")
        (backward-char)
        (font-lock-fontify-region (point) (line-end-position))
        (should (eq (get-text-property (point) 'face)
                    (if separate 'font-lock-function-name-face 'font-lock-comment-face)))))))

(ert-deftest gwern-gtx-long-line-detection ()
  (let ((long-line-threshold 20))
    (with-temp-buffer
      (insert "---\n/a\nTitle\nA\n\n\n\n\nShort text\n")
      (gtx-mode)
      (should-not long-line-threshold)
      (should (= 20 (default-value 'long-line-threshold)))
      (goto-char (point-max))
      (insert "multiple\nshort lines\nin a large paste\n")
      (should-not long-line-threshold)
      (insert "still short")
      (should-not long-line-threshold)
      (insert (make-string 10 ?x))
      (should (= 20 long-line-threshold))
      (should-not (memq #'gtx--check-edited-lines after-change-functions)))
    (with-temp-buffer
      ;; An existing long line, even an unterminated one, needs the
      ;; normal display shortcuts from the outset.
      (insert "---\n/a\n" (make-string 25 ?x))
      (gtx-mode)
      (should (= 20 long-line-threshold)))
    (with-temp-buffer
      (insert "---\n/a\n" (make-string 12 ?a) "\n" (make-string 12 ?b))
      (gtx-mode)
      (should-not long-line-threshold)
      (search-backward "\n")
      (narrow-to-region (point) (1+ (point)))
      (delete-char 1)
      (should (buffer-narrowed-p))
      (should (= 20 long-line-threshold))))
  (let ((long-line-threshold nil))
    (with-temp-buffer
      (insert "---\n/a\n" (make-string 100 ?x))
      (gtx-mode)
      (should-not (memq #'gtx--check-edited-lines after-change-functions)))))

(ert-deftest gwern-gtx-antiblink-stays-in-record ()
  ;; A real key runs this hook after insertion.  A direct call to
  ;; self-insert-command alone misses the expensive syntax check.
  (with-temp-buffer
    (insert "---\n/a\nTitle\nA\n\n\n\n\n<!-- unfinished\n")
    (let ((second (point)))
      (insert "---\n/b\nTitle\nB\n\n\n\n\nword\nmore\n")
      (gtx-mode)
      (search-backward "word")
      (let* ((parse syntax-propertize-function)
             (syntax-propertize-function
              (lambda (start end)
                (should (>= start second))
                (funcall parse start end)))
             (jit-lock-antiblink-grace 2)
             (jit-lock--antiblink-line-beginning-position (make-marker))
             (jit-lock--antiblink-string-or-comment nil)
             (jit-lock--antiblink-grace-timer nil))
        (unwind-protect
            (progn
              (jit-lock--antiblink-post-command)
              (insert "x")
              (jit-lock--antiblink-post-command)
              (should-not jit-lock--antiblink-string-or-comment)
              (insert "<!-- ")
              (jit-lock--antiblink-post-command)
              (should jit-lock--antiblink-string-or-comment)
              (should (timerp jit-lock--antiblink-grace-timer))
              (insert " -->")
              (jit-lock--antiblink-post-command)
              (should-not jit-lock--antiblink-string-or-comment)
              (should-not jit-lock--antiblink-grace-timer)
              (should (< syntax-propertize--done second)))
          (when jit-lock--antiblink-grace-timer
            (cancel-timer jit-lock--antiblink-grace-timer)))))))

(ert-deftest gwern-gtx-line-cache-edits ()
  (with-temp-buffer
    ;; Enough short lines to activate the large-buffer mode-line path.
    (insert (apply #'concat (make-list 10000 (concat (make-string 100 ?α) "\n"))))
    (gtx-mode)
    (should (memq #'gtx--line-change after-change-functions))
    (buffer-enable-undo)
    (cl-labels ((check ()
                  (let ((p (point)))
                    (should (= (gtx--line-number) (line-number-at-pos)))
                    (should (= p (point))))))
      (dolist (p (list 1 16384 16385 16464 700000 (point-max)))
        (goto-char p)
        (check))
      (let ((saved (car gtx--line-cache)))
        (undo-boundary)
        (insert "a\nβ\n")
        (check)
        ;; Don't rescan the prefix on every key or newline.
        (should (memq saved gtx--line-cache))
        (undo-boundary)
        (undo-only 1)
        (check))
      (let ((original (point)))
        (save-restriction
          (narrow-to-region 5 10)
          (goto-char 5)
          (insert "\n"))
        (goto-char original)
        (check))
      ;; Invalidate even when the earlier edit bypassed change hooks.
      (let ((inhibit-modification-hooks t))
        (save-excursion (goto-char 1) (insert "\n")))
      (insert "x")
      (check)
      (delete-region 1 101)
      (check))))

(ert-deftest gwern-gtx-line-format-fallbacks ()
  (with-temp-buffer
    (insert "a\nb\n")
    (gtx-mode)
    (should-not (memq #'gtx--line-change after-change-functions))
    (let ((mode-line-position-line-format '(" L%l"))
          (line-number-display-limit nil)
          (line-number-display-limit-width 200)
          (field 'mode-line-position-line-format))
      (should (equal (gtx--position-format field) " L3"))
      (save-restriction
        (narrow-to-region 3 5)
        (should (eq (gtx--position-format field) field)))
      (let ((mode-line-position-line-format '(" at %l")))
        (should (eq (gtx--position-format field) field)))
      (let ((line-number-display-limit 1))
        (should (eq (gtx--position-format field) field))))))

;;; markdown-test.el ends here
