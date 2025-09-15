(require 'cl-lib)
(load-file "p-path.el")

(cl-defun test-print (&key code expected (evaluate t))
  "Test function that prints CODE, EXPECTED result, evaluates CODE and prints result.
If EVALUATE is t (default), compares result with expected and prints status.
Returns t if test passes, nil if it fails."
  (let ((result (eval code)))
    (princ (format "Code:     %s\n" code))
    (princ (format "Expected: %s\n" expected))
    (princ (format "Result:   %s\n" result))
    (when evaluate
      (let ((passed (equal result expected)))
        (princ (format "Status:   %s\n" (if passed "PASS" "FAIL")))
        (princ "\n")
        passed))))

;; Run all tests and check if they pass
(let ((all-tests-pass
       (cl-every #'identity
                 (list
                  ;; Test 1: Basic path construction
                  (test-print :code '(p-path "foo" / "bar" / bazz)
                              :expected "foo/bar/bazz")

                  ;; Test 2: Mixed string and symbol components
                  (test-print :code '(p-path "foo/bar" / bazz)
                              :expected "foo/bar/bazz")

                  ;; Test 3: Path with trailing slash
                  (test-print :code '(p-path "foo//bar" /baz/)
                              :expected "foo/bar/baz/")

                  ;; Test 4: Variable expansion with backtick
                  (let ((user-emacs-directory "~/.emacs.d/"))
                    (test-print :code '(p-path `,user-emacs-directory / foo bar .. bazz /)
                                :expected "~/.emacs.d/foo/bar/../bazz/"))

                  ;; Test 5: Variable binding
                  (let ((my-dir "/home/user"))
                    (test-print :code '(p-path my-dir / "subdir" / file.txt)
                                :expected "/home/user/subdir/file.txt"))

                  ;; Test 6: Custom separator
                  (test-print :code '(p-path "foo" / "bar" / bazz :separator "\\")
                              :expected "foo\\bar\\bazz")

                  ;; Test 7: Default vs custom separator
                  (test-print :code '(p-path "a" / "b")
                              :expected "a/b")

                  (test-print :code '(p-path "a" / "b" :separator "\\")
                              :expected "a\\b")

                  ;; Test 8: Windows hosts file path
                  (test-print :code '(p-path C: / Windows / System32 / drivers / etc / hosts :separator "\\")
                              :expected "C:\\Windows\\System32\\drivers\\etc\\hosts")))))

  ;; Print joyful message if all tests pass
  (if all-tests-pass
      (princ "🎉 Hooray! All tests passed successfully! The p-path macro is working perfectly! 🚀✨\n")
    (princ "❌ Some tests failed. Please check the output above.\n")))
