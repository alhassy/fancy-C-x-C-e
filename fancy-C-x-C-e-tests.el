;;; fancy-C-x-C-e-tests.el --- ERT tests for fancy-C-x-C-e.el  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with:
;;   emacs --batch -l fancy-C-x-C-e.el -l fancy-C-x-C-e-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'fancy-C-x-C-e)

;; ─── Helpers ──────────────────────────────────────────────────────────────────

(defmacro fce-test--with-temp-elisp-buffer (source &rest body)
  "Eval BODY with a temp `emacs-lisp-mode' buffer containing SOURCE.
Point is placed at the end of SOURCE so `eval-last-sexp' sees the form."
  (declare (indent 1))
  `(with-temp-buffer
     (emacs-lisp-mode)
     (insert ,source)
     ;; Point must be after the closing paren for eval-last-sexp.
     ,@body))

(defmacro fce-test--with-registration (form-head body-fn &rest test-body)
  "Register BODY-FN for FORM-HEAD, run TEST-BODY, then unregister."
  (declare (indent 2))
  `(unwind-protect
       (progn
         (fancy-C-x-C-e-register ,form-head ,body-fn)
         ,@test-body)
     (fancy-C-x-C-e-unregister ,form-head)))

(defun fce-test--eval-last-sexp (&optional arg)
  "Call `eval-last-sexp' with ARG, silencing void-function errors.
Test forms use symbols like `fce--test-fire' that are not real
functions; the dispatch advice fires BEFORE the error propagates,
so suppressing the error lets us test extension side-effects cleanly.
`eval-expression-debug-on-error' is bound to nil so the debugger
does not intercept the error before our `condition-case' sees it."
  (let ((eval-expression-debug-on-error nil))
    (condition-case _err
        (eval-last-sexp arg)
      (void-function nil)
      (invalid-function nil))))

;; ─── Group 1: Registration API ────────────────────────────────────────────────

(ert-deftest fce/register-stores-entry ()
  "`fancy-C-x-C-e-register' makes `registered-p' return non-nil."
  (fce-test--with-registration 'fce--test-head-a #'ignore
    (should (fancy-C-x-C-e-registered-p 'fce--test-head-a))))

(ert-deftest fce/unregister-removes-entry ()
  "`fancy-C-x-C-e-unregister' makes `registered-p' return nil."
  (fancy-C-x-C-e-register 'fce--test-head-b #'ignore)
  (fancy-C-x-C-e-unregister 'fce--test-head-b)
  (should-not (fancy-C-x-C-e-registered-p 'fce--test-head-b)))

(ert-deftest fce/unregister-unknown-is-no-op ()
  "`fancy-C-x-C-e-unregister' on an unknown key does not error."
  (should (progn (fancy-C-x-C-e-unregister 'fce--definitely-not-registered) t)))

(ert-deftest fce/re-register-replaces-entry ()
  "Registering the same head twice replaces the first entry."
  (let (captured)
    (fce-test--with-registration 'fce--test-rr
        (lambda (_form) (setq captured 'first))
      (fancy-C-x-C-e-register 'fce--test-rr
        (lambda (_form) (setq captured 'second)))
      (fce-test--with-temp-elisp-buffer "(fce--test-rr)"
        (let ((load-file-name nil))
          (fce-test--eval-last-sexp nil)))
      (should (eq captured 'second)))))

(ert-deftest fce/define-macro-also-registers ()
  "`define-C-x-C-e-extension' stores a retrievable entry."
  (unwind-protect
      (progn
        (define-C-x-C-e-extension fce--test-macro-head (a b)
          (ignore a b))
        (should (fancy-C-x-C-e-registered-p 'fce--test-macro-head)))
    (fancy-C-x-C-e-unregister 'fce--test-macro-head)))

(ert-deftest fce/low-level-register-receives-full-form ()
  "Low-level body-fn receives the full sexp including the head."
  (let (received)
    (fce-test--with-registration 'fce--test-full-form
        (lambda (form) (setq received form))
      (fce-test--with-temp-elisp-buffer "(fce--test-full-form 1 2 3)"
        (let ((load-file-name nil))
          (fce-test--eval-last-sexp nil)))
      (should (equal received '(fce--test-full-form 1 2 3))))))

;; ─── Group 2: Extension fires after eval ──────────────────────────────────────

(ert-deftest fce/run-fires-after-eval ()
  "Extension body runs after `eval-last-sexp' for a registered form."
  (let (fired)
    (fce-test--with-registration 'fce--test-fire
        (lambda (_form) (setq fired t))
      (fce-test--with-temp-elisp-buffer "(fce--test-fire)"
        (let ((load-file-name nil))
          (fce-test--eval-last-sexp nil)))
      (should fired))))

(ert-deftest fce/macro-body-receives-destructured-args ()
  "`define-C-x-C-e-extension' body receives ARG-LIST bindings."
  (let (got-a got-b)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension fce--test-destruct (a b _c)
            (setq got-a a got-b b))
          (fce-test--with-temp-elisp-buffer "(fce--test-destruct 10 20 30)"
            (let ((load-file-name nil))
              (fce-test--eval-last-sexp nil)))
          (should (equal got-a 10))
          (should (equal got-b 20)))
      (fancy-C-x-C-e-unregister 'fce--test-destruct))))

(ert-deftest fce/short-form-args-padded-with-nil ()
  "ARG-LIST positions beyond the actual form tail receive nil."
  (let (got-c)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension fce--test-pad (a b c)
            (ignore a b)
            (setq got-c c))
          ;; Form has only one arg; c should be nil.
          (fce-test--with-temp-elisp-buffer "(fce--test-pad 99)"
            (let ((load-file-name nil))
              (fce-test--eval-last-sexp nil)))
          (should (null got-c)))
      (fancy-C-x-C-e-unregister 'fce--test-pad))))

(ert-deftest fce/unregistered-forms-pass-through ()
  "Unregistered expressions evaluate normally with no side effect."
  ;; No error, no extra dispatch.
  (fce-test--with-temp-elisp-buffer "(+ 1 2)"
    (should (progn (eval-last-sexp nil) t))))

;; ─── Group 3: Suppressed during file load ─────────────────────────────────────

(ert-deftest fce/suppressed-when-load-file-name-non-nil ()
  "Extension does NOT fire when `load-file-name' is non-nil."
  (let (fired)
    (fce-test--with-registration 'fce--test-suppress
        (lambda (_form) (setq fired t))
      (fce-test--with-temp-elisp-buffer "(fce--test-suppress)"
        (let ((load-file-name "/some/file.el"))
          (fce-test--eval-last-sexp nil)))
      (should-not fired))))

(ert-deftest fce/fires-when-load-file-name-nil ()
  "Extension fires when `load-file-name' is nil (interactive eval)."
  (let (fired)
    (fce-test--with-registration 'fce--test-interactive
        (lambda (_form) (setq fired t))
      (fce-test--with-temp-elisp-buffer "(fce--test-interactive)"
        (let ((load-file-name nil))
          (fce-test--eval-last-sexp nil)))
      (should fired))))

;; ─── Group 4: current-prefix-arg branching ────────────────────────────────────

(ert-deftest fce/current-prefix-arg-available-in-body ()
  "`current-prefix-arg' is visible inside the extension body."
  (let (saw-prefix)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension fce--test-prefix (_a)
            (setq saw-prefix current-prefix-arg))
          (fce-test--with-temp-elisp-buffer "(fce--test-prefix 1)"
            (let ((load-file-name nil)
                  (current-prefix-arg 4))
              (fce-test--eval-last-sexp 4)))
          (should (equal saw-prefix 4)))
      (fancy-C-x-C-e-unregister 'fce--test-prefix))))

(ert-deftest fce/no-prefix-arg-is-nil-in-body ()
  "Without C-u, `current-prefix-arg' is nil inside the body."
  (let (saw-prefix)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension fce--test-no-prefix (_a)
            (setq saw-prefix current-prefix-arg))
          (fce-test--with-temp-elisp-buffer "(fce--test-no-prefix 1)"
            (let ((load-file-name nil)
                  (current-prefix-arg nil))
              (fce-test--eval-last-sexp nil)))
          (should (null saw-prefix)))
      (fancy-C-x-C-e-unregister 'fce--test-no-prefix))))

;; ─── Group 5: fancy-C-x-C-e-value ───────────────────────────────────────────

(ert-deftest fce/value-is-bound-in-extension-body ()
  "`fancy-C-x-C-e-value' holds the return value of `eval-last-sexp'."
  ;; `identity' is a real function so eval-last-sexp returns its argument.
  (let (captured)
    (fce-test--with-registration 'identity
        (lambda (_form) (setq captured fancy-C-x-C-e-value))
      (fce-test--with-temp-elisp-buffer "(identity 42)"
        (let ((load-file-name nil))
          (eval-last-sexp nil)))
      (should (equal captured 42)))))

(ert-deftest fce/macro-value-is-bound-in-extension-body ()
  "`fancy-C-x-C-e-value' is visible inside a `define-C-x-C-e-extension' body.
Regression: `(defvar ...)' inside the lambda body failed to mark the variable
as special under interpreted `lexical-binding: t' code, so the body saw the
global nil instead of the dynamic binding set by `--dispatch'."
  (let (captured)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension + (&rest _)
            (setq captured fancy-C-x-C-e-value))
          (fce-test--with-temp-elisp-buffer "(+ 10 32)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (should (equal captured 42)))
      (fancy-C-x-C-e-unregister '+))))

(ert-deftest fce/value-is-nil-outside-extension-body ()
  "`fancy-C-x-C-e-value' is nil between invocations (not leaked)."
  (should (null fancy-C-x-C-e-value)))

;; ─── Group 6: Multiple extensions coexist ───────────────────────────────────

(ert-deftest fce/multiple-registrations-dispatch-independently ()
  "Evaluating form-a fires only form-a's extension, not form-b's."
  (let (fired-a fired-b)
    (fce-test--with-registration 'fce--multi-a
        (lambda (_form) (setq fired-a t))
      (fce-test--with-registration 'fce--multi-b
          (lambda (_form) (setq fired-b t))
        (fce-test--with-temp-elisp-buffer "(fce--multi-a)"
          (let ((load-file-name nil))
            (fce-test--eval-last-sexp nil)))
        (should fired-a)
        (should-not fired-b)
        (setq fired-a nil)
        (fce-test--with-temp-elisp-buffer "(fce--multi-b)"
          (let ((load-file-name nil))
            (fce-test--eval-last-sexp nil)))
        (should fired-b)
        (should-not fired-a)))))

(ert-deftest fce/dispatch-advice-is-installed ()
  "`fancy-C-x-C-e--dispatch' is in the advice chain for `eval-last-sexp'."
  (let (found)
    (advice-mapc (lambda (fn _props)
                   (when (eq fn #'fancy-C-x-C-e--dispatch)
                     (setq found t)))
                 #'eval-last-sexp)
    (should found)))

;; ─── Group 6: Named extensions and undefine ─────────────────────────────────

(ert-deftest fce/named-extension-registers ()
  "`:named' clause stores entry and the extension is registered under FORM-HEAD."
  (unwind-protect
      (progn
        (define-C-x-C-e-extension fce--test-named-head (x)
          :named fce--test-named-ext
          (ignore x))
        (should (fancy-C-x-C-e-registered-p 'fce--test-named-head))
        ;; The name table maps alias → form-head.
        (should (eq (gethash 'fce--test-named-ext fancy-C-x-C-e--names)
                    'fce--test-named-head)))
    (undefine-C-x-C-e-extension fce--test-named-head)))

(ert-deftest fce/undefine-removes-entry-by-form-head ()
  "`undefine-C-x-C-e-extension' with the form-head removes the entry."
  (define-C-x-C-e-extension fce--test-ud-head (_x)
    :named fce--test-ud
    nil)
  (should (fancy-C-x-C-e-registered-p 'fce--test-ud-head))
  (undefine-C-x-C-e-extension fce--test-ud-head)
  (should-not (fancy-C-x-C-e-registered-p 'fce--test-ud-head))
  ;; The alias should be cleaned up too.
  (should-not (gethash 'fce--test-ud fancy-C-x-C-e--names)))

(ert-deftest fce/undefine-leaves-other-extensions-untouched ()
  "`undefine-C-x-C-e-extension' removes exactly the targeted head and no others.
Registers two independent extensions (each with a `:named' alias), undefines
one by form-head, then verifies the other is still present in both the main
registry and the names table."
  (define-C-x-C-e-extension fce--test-iso-head-a (_x)
    :named fce--test-iso-ext-a
    nil)
  (define-C-x-C-e-extension fce--test-iso-head-b (_x)
    :named fce--test-iso-ext-b
    nil)
  (unwind-protect
      (progn
        (undefine-C-x-C-e-extension fce--test-iso-head-a)
        ;; Axed head is gone.
        (should-not (fancy-C-x-C-e-registered-p 'fce--test-iso-head-a))
        (should-not (gethash 'fce--test-iso-ext-a fancy-C-x-C-e--names))
        ;; Sibling head and its alias survive untouched.
        (should     (fancy-C-x-C-e-registered-p 'fce--test-iso-head-b))
        (should (eq (gethash 'fce--test-iso-ext-b fancy-C-x-C-e--names)
                    'fce--test-iso-head-b)))
    (undefine-C-x-C-e-extension fce--test-iso-head-b)))

(ert-deftest fce/undefine-mirror-syntax ()
  "`undefine-C-x-C-e-extension' accepts the same ARG-LIST and body as `define-'."
  ;; You can literally prefix `un' to the define form and it works.
  (define-C-x-C-e-extension fce--test-mirror (a b)
    :named fce--test-mirror-ext
    "Docstring."
    (ignore a b))
  (should (fancy-C-x-C-e-registered-p 'fce--test-mirror))
  (undefine-C-x-C-e-extension fce--test-mirror (a b)
    :named fce--test-mirror-ext
    "Docstring."
    (ignore a b))
  (should-not (fancy-C-x-C-e-registered-p 'fce--test-mirror))
  (should-not (gethash 'fce--test-mirror-ext fancy-C-x-C-e--names)))

(ert-deftest fce/extension-docstring-is-accepted ()
  "A docstring after `:named' (or after ARG-LIST) does not break registration."
  (unwind-protect
      (progn
        (define-C-x-C-e-extension fce--test-docstr (x)
          :named fce--test-docstr-ext
          "This is the extension docstring."
          (ignore x))
        (should (fancy-C-x-C-e-registered-p 'fce--test-docstr)))
    (undefine-C-x-C-e-extension fce--test-docstr)))

;; ─── Group 6b: undefine-all-C-x-C-e-extensions-for ──────────────────────────

(ert-deftest fce/undefine-all-removes-registry-entry ()
  "`undefine-all-C-x-C-e-extensions-for' removes the FORM-HEAD from the registry."
  (define-C-x-C-e-extension fce--test-uall-head (_x)
    :named fce--test-uall-ext
    nil)
  (should (fancy-C-x-C-e-registered-p 'fce--test-uall-head))
  (undefine-all-C-x-C-e-extensions-for fce--test-uall-head)
  (should-not (fancy-C-x-C-e-registered-p 'fce--test-uall-head)))

(ert-deftest fce/undefine-all-sweeps-all-aliases ()
  "`undefine-all-C-x-C-e-extensions-for' removes every `:named' alias for FORM-HEAD."
  ;; Simulate multiple named registrations against the same head by writing
  ;; directly to the names table (the macro only keeps the last body-fn).
  (define-C-x-C-e-extension fce--test-uall2-head (_x)
    :named fce--test-uall2-ext-a
    nil)
  ;; Manually insert a second alias pointing to the same head.
  (puthash 'fce--test-uall2-ext-b 'fce--test-uall2-head fancy-C-x-C-e--names)
  (undefine-all-C-x-C-e-extensions-for fce--test-uall2-head)
  (should-not (gethash 'fce--test-uall2-ext-a fancy-C-x-C-e--names))
  (should-not (gethash 'fce--test-uall2-ext-b fancy-C-x-C-e--names))
  (should-not (fancy-C-x-C-e-registered-p 'fce--test-uall2-head)))

(ert-deftest fce/undefine-all-is-no-op-for-unknown-head ()
  "`undefine-all-C-x-C-e-extensions-for' on an unknown head does not error."
  (should (progn (undefine-all-C-x-C-e-extensions-for fce--never-registered-uall) t)))

;; ─── Group 7: Built-in defvar smoke tests ─────────────────────────────────────

(ert-deftest fce/defvar-sets-value-on-eval ()
  "C-x C-e on `(defvar var 42)' sets var to 42."
  ;; Use `set' / `symbol-value' to avoid a local `let' shadowing
  ;; the global set that the extension performs.
  (set 'fce--smoke-var nil)
  (fce-test--with-temp-elisp-buffer "(defvar fce--smoke-var 42)"
    (let ((load-file-name nil)
          (current-prefix-arg nil))
      (eval-last-sexp nil)))
  (should (equal (symbol-value 'fce--smoke-var) 42)))

(ert-deftest fce/defvar-resets-existing-value ()
  "Re-evaluating `(defvar var 42)' resets the variable even if already bound."
  (defvar fce--smoke-var2 nil)
  (setq fce--smoke-var2 999)
  (fce-test--with-temp-elisp-buffer "(defvar fce--smoke-var2 42)"
    (let ((load-file-name nil)
          (current-prefix-arg nil))
      (eval-last-sexp nil)))
  (should (equal fce--smoke-var2 42)))

(ert-deftest fce/defvar-bare-no-error ()
  "Bare `(defvar var)' (no value) evaluates without error and without setq."
  (fce-test--with-temp-elisp-buffer "(defvar fce--smoke-bare)"
    (let ((load-file-name nil))
      (should (progn (eval-last-sexp nil) t)))))

(ert-deftest fce/defvar-suppressed-during-file-load ()
  "The defvar extension does not fire when `load-file-name' is non-nil.
We test this by verifying the extension callback is not invoked, not by
checking the variable's value ---Emacs's own `eval-last-sexp' may reset
the variable via its internal `defvar' handling regardless."
  (let (extension-fired)
    ;; Temporarily shadow the built-in defvar extension.
    (let ((orig (gethash 'defvar fancy-C-x-C-e--registry)))
      (unwind-protect
          (progn
            (puthash 'defvar
                     (lambda (_form) (setq extension-fired t))
                     fancy-C-x-C-e--registry)
            (defvar fce--smoke-load nil)
            (setq fce--smoke-load 'untouched)
            (fce-test--with-temp-elisp-buffer "(defvar fce--smoke-load 42)"
              (let ((load-file-name "/some/init.el"))
                (eval-last-sexp nil)))
            (should-not extension-fired))
        (if orig
            (puthash 'defvar orig fancy-C-x-C-e--registry)
          (remhash 'defvar fancy-C-x-C-e--registry))))))

(ert-deftest fce/defvar-with-prefix-arg-messages-value ()
  "C-u C-x C-e on a defvar produces a message about the variable.
We verify the extension's message side-effect; we do not assert on
the final value of the variable because Emacs's own `eval-last-sexp'
may reset it via its internal `defvar' handling independently."
  (defvar fce--smoke-prefix 'original)
  (setq fce--smoke-prefix 'original)
  (let (messaged)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq messaged (apply #'format fmt args)))))
      (fce-test--with-temp-elisp-buffer "(defvar fce--smoke-prefix 'new-value)"
        (let ((load-file-name nil)
              (current-prefix-arg 4))
          (eval-last-sexp 4))))
    ;; A message must have been produced mentioning the variable name.
    (should (stringp messaged))
    (should (string-match-p "fce--smoke-prefix" messaged))))

;; ─── Group 8: (&any HEAD-VAR) catch-all extensions ──────────────────────────

(ert-deftest fce/any-fires-for-every-compound-form ()
  "`(&any head)' catch-all fires regardless of which symbol heads the form."
  (let (fire-count)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension (&any _h) (&rest _)
            (setq fire-count (1+ (or fire-count 0))))
          ;; Fire on two different heads.
          (fce-test--with-temp-elisp-buffer "(identity 1)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (fce-test--with-temp-elisp-buffer "(+ 2 3)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (should (equal fire-count 2)))
      (setq fancy-C-x-C-e--catch-all nil))))

(ert-deftest fce/any-head-var-is-bound ()
  "The HEAD-VAR in `(&any HEAD-VAR)' is bound to `(car form)' in the body."
  (let (captured-head)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension (&any head) (&rest _)
            (setq captured-head head))
          (fce-test--with-temp-elisp-buffer "(identity 42)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (should (eq captured-head 'identity)))
      (setq fancy-C-x-C-e--catch-all nil))))

(ert-deftest fce/any-fires-after-specific-head ()
  "Specific-head extension fires first; catch-all fires after.  Both fire."
  (let (order)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension identity (_x)
            (push 'specific order))
          (define-C-x-C-e-extension (&any _h) (&rest _)
            (push 'catch-all order))
          (fce-test--with-temp-elisp-buffer "(identity 1)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          ;; `push' prepends, so reverse to get chronological order.
          (should (equal (reverse order) '(specific catch-all))))
      (fancy-C-x-C-e-unregister 'identity)
      (setq fancy-C-x-C-e--catch-all nil))))

(ert-deftest fce/any-does-not-fire-for-atoms ()
  "Catch-all does NOT fire when `eval-last-sexp' sees a bare atom (non-cons)."
  (let (fired)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension (&any _h) (&rest _)
            (setq fired t))
          ;; A bare integer is not a cons form.
          (fce-test--with-temp-elisp-buffer "42"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (should-not fired))
      (setq fancy-C-x-C-e--catch-all nil))))

(ert-deftest fce/any-reregister-replaces ()
  "A second `(&any ...)' registration replaces the first."
  (let (saw-first saw-second)
    (unwind-protect
        (progn
          (define-C-x-C-e-extension (&any _h) (&rest _)
            (setq saw-first t))
          (define-C-x-C-e-extension (&any _h) (&rest _)
            (setq saw-second t))
          (fce-test--with-temp-elisp-buffer "(identity 1)"
            (let ((load-file-name nil))
              (eval-last-sexp nil)))
          (should-not saw-first)
          (should saw-second))
      (setq fancy-C-x-C-e--catch-all nil))))

(ert-deftest fce/any-named-undefine-clears ()
  "`:named' alias + `undefine-C-x-C-e-extension' clears the catch-all."
  (unwind-protect
      (progn
        (define-C-x-C-e-extension (&any _h) (&rest _)
          :named fce--test-any-named
          nil)
        (should (fancy-C-x-C-e-catch-all-p))
        (undefine-C-x-C-e-extension fce--test-any-named)
        (should-not (fancy-C-x-C-e-catch-all-p))
        ;; Alias must also be gone from the names table.
        (should-not (gethash 'fce--test-any-named fancy-C-x-C-e--names)))
    (setq fancy-C-x-C-e--catch-all nil)
    (remhash 'fce--test-any-named fancy-C-x-C-e--names)))

(ert-deftest fce/any-undefine-direct ()
  "`(undefine-C-x-C-e-extension (&any _))' clears the catch-all slot."
  (unwind-protect
      (progn
        (define-C-x-C-e-extension (&any _h) (&rest _) nil)
        (should (fancy-C-x-C-e-catch-all-p))
        (undefine-C-x-C-e-extension (&any _h))
        (should-not (fancy-C-x-C-e-catch-all-p)))
    (setq fancy-C-x-C-e--catch-all nil)))

(ert-deftest fce/catch-all-p-predicate ()
  "`fancy-C-x-C-e-catch-all-p' reflects registration state accurately."
  (should-not (fancy-C-x-C-e-catch-all-p))
  (unwind-protect
      (progn
        (define-C-x-C-e-extension (&any _h) (&rest _) nil)
        (should (fancy-C-x-C-e-catch-all-p)))
    (setq fancy-C-x-C-e--catch-all nil))
  (should-not (fancy-C-x-C-e-catch-all-p)))

;; ─── Group 9: Flash highlighting ────────────────────────────────────────────

(ert-deftest fce/flash-region-creates-overlay ()
  "`fancy-C-x-C-e--flash-region' creates an overlay tagged `fce-flash' in range."
  (with-temp-buffer
    (insert "hello")
    (let ((fancy-C-x-C-e-flash-mode t)
          (timer (fancy-C-x-C-e--flash-region 1 6)))
      (unwind-protect
          (let ((ovs (cl-remove-if-not
                      (lambda (o) (overlay-get o 'fce-flash))
                      (overlays-in 1 6))))
            (should (= 1 (length ovs)))
            (should (eq (overlay-get (car ovs) 'face)
                        'fancy-C-x-C-e-flash)))
        (when timer (cancel-timer timer))))))

(ert-deftest fce/flash-region-error-face ()
  "`fancy-C-x-C-e--flash-region' uses the error face when ERRORP is non-nil."
  (with-temp-buffer
    (insert "hello")
    (let ((fancy-C-x-C-e-flash-mode t)
          (timer (fancy-C-x-C-e--flash-region 1 6 t)))
      (unwind-protect
          (let ((ovs (cl-remove-if-not
                      (lambda (o) (overlay-get o 'fce-flash))
                      (overlays-in 1 6))))
            (should (= 1 (length ovs)))
            (should (eq (overlay-get (car ovs) 'face)
                        'fancy-C-x-C-e-flash-error)))
        (when timer (cancel-timer timer))))))

(ert-deftest fce/flash-region-disabled-when-mode-off ()
  "`fancy-C-x-C-e--flash-region' returns nil and creates no overlay when mode is off."
  ;; `fancy-C-x-C-e-flash-mode' is a global minor mode, so we toggle it off
  ;; and restore it with `unwind-protect' rather than relying on `let' scoping.
  (fancy-C-x-C-e-flash-mode -1)
  (unwind-protect
      (with-temp-buffer
        (insert "hello")
        (let ((result (fancy-C-x-C-e--flash-region 1 6)))
          (should (null result))
          (should (null (cl-remove-if-not
                         (lambda (o) (overlay-get o 'fce-flash))
                         (overlays-in 1 6))))))
    (fancy-C-x-C-e-flash-mode 1)))

(ert-deftest fce/flash-fires-on-successful-eval ()
  "Dispatch calls `fancy-C-x-C-e--flash-region' with ERRORP=nil on success."
  (let (recorded-errorp called)
    (cl-letf (((symbol-function 'fancy-C-x-C-e--flash-region)
               (lambda (_s _e &optional errorp)
                 (setq called t recorded-errorp errorp)
                 nil)))                       ; return nil (no real timer)
      (fce-test--with-temp-elisp-buffer "(+ 1 2)"
        (let ((load-file-name nil)
              (fancy-C-x-C-e-flash-mode t))
          (eval-last-sexp nil))))
    (should called)
    (should-not recorded-errorp)))

(ert-deftest fce/flash-fires-error-face-on-failed-eval ()
  "Dispatch calls `fancy-C-x-C-e--flash-region' with ERRORP=t on eval error."
  (let (error-flash-called)
    (cl-letf (((symbol-function 'fancy-C-x-C-e--flash-region)
               (lambda (_s _e &optional errorp)
                 (when errorp (setq error-flash-called t))
                 nil)))
      (fce-test--with-temp-elisp-buffer "(fce--definitely-no-such-fn)"
        (let ((load-file-name nil)
              (fancy-C-x-C-e-flash-mode t)
              (eval-expression-debug-on-error nil))
          (condition-case _err
              (eval-last-sexp nil)
            (error nil)))))
    (should error-flash-called)))

(ert-deftest fce/flash-suppressed-during-file-load ()
  "`fancy-C-x-C-e--flash-region' is never called when `load-file-name' is non-nil."
  (let (flash-called)
    (cl-letf (((symbol-function 'fancy-C-x-C-e--flash-region)
               (lambda (&rest _) (setq flash-called t) nil)))
      (fce-test--with-temp-elisp-buffer "(+ 1 2)"
        (let ((load-file-name "/some/init.el")
              (fancy-C-x-C-e-flash-mode t))
          (eval-last-sexp nil))))
    (should-not flash-called)))

(ert-deftest fce/flash-works-on-atom ()
  "Flash bounds-capture succeeds for a bare integer (non-cons sexp)."
  ;; We just check that no error is raised and the flash helper is called.
  (let (flash-called)
    (cl-letf (((symbol-function 'fancy-C-x-C-e--flash-region)
               (lambda (&rest _) (setq flash-called t) nil)))
      (fce-test--with-temp-elisp-buffer "42"
        (let ((load-file-name nil)
              (fancy-C-x-C-e-flash-mode t))
          (eval-last-sexp nil))))
    (should flash-called)))

;; ─── Group 10: Inner-sexp navigation ─────────────────────────────────────────

(ert-deftest fce/inner-prefix-p-minus-symbol ()
  "`fce--inner-prefix-p' recognises the symbol `- (produced by C-u -)."
  (should     (fce--inner-prefix-p '-))
  (should-not (fce--inner-prefix-p nil))
  (should-not (fce--inner-prefix-p 4))
  (should-not (fce--inner-prefix-p '(4))))

(ert-deftest fce/inner-prefix-p-negative-integers ()
  "`fce--inner-prefix-p' recognises negative integers."
  (should     (fce--inner-prefix-p -1))
  (should     (fce--inner-prefix-p -4))
  (should     (fce--inner-prefix-p -100))
  (should-not (fce--inner-prefix-p 1))
  (should-not (fce--inner-prefix-p 0)))

(ert-deftest fce/compute-inner-target-nil-for-normal-prefix ()
  "`fce--compute-inner-target' returns nil for nil and positive prefixes."
  (should (null (fce--compute-inner-target nil)))
  (should (null (fce--compute-inner-target 4)))
  (should (null (fce--compute-inner-target '(4)))))

(ert-deftest fce/compute-inner-target-1-level-up ()
  "`fce--compute-inner-target' with -1 returns position after enclosing list."
  ;; Buffer: "(identity (+ 1 2))"
  ;; Point after the inner ")", C-u -1 should target the outer close paren.
  (fce-test--with-temp-elisp-buffer "(identity (+ 1 2))"
    ;; Point is already at end of buffer = after the outer ")".
    ;; Move inside: position after "(+ 1 2)" but still inside "(identity ...)"
    (goto-char (1- (point-max)))   ; one before outer ")"
    (backward-sexp)                ; jump to start of "(+ 1 2)"
    (forward-sexp)                 ; back to end of "(+ 1 2)"
    (let ((target (fce--compute-inner-target -1)))
      (should (equal target (point-max))))))

(ert-deftest fce/compute-inner-target-graceful-at-toplevel ()
  "`fce--compute-inner-target' returns nil when not inside any list."
  (fce-test--with-temp-elisp-buffer "42"
    (should (null (fce--compute-inner-target -1)))))

(ert-deftest fce/dispatch-inner-evals-enclosing-list ()
  "C-u -1 C-x C-e on a form inside a list evaluates the enclosing list."
  ;; (identity (+ 1 2)) --- point after "(+ 1 2)", prefix -1 should eval
  ;; the whole (identity ...) form, returning 3.
  (fce-test--with-temp-elisp-buffer "(identity (+ 1 2))"
    (goto-char (1- (point-max)))
    (backward-sexp)
    (forward-sexp)
    (let ((load-file-name nil)
          (current-prefix-arg -1)
          result)
      (setq result (eval-last-sexp -1))
      (should (equal result 3)))))

(ert-deftest fce/inner-eval-does-not-move-point ()
  "After inner-eval dispatch, point remains where it was before the call."
  (fce-test--with-temp-elisp-buffer "(identity (+ 1 2))"
    (goto-char (1- (point-max)))
    (backward-sexp)
    (forward-sexp)
    (let ((pos-before (point))
          (load-file-name nil))
      (eval-last-sexp -1)
      (should (= (point) pos-before)))))

(provide 'fancy-C-x-C-e-tests)
;;; fancy-C-x-C-e-tests.el ends here
