;;; fancy-C-x-C-e.el --- Unified interactive-eval dispatch for C-x C-e  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Musa Al-hassy

;; Author: Musa Al-hassy <alhassy@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (cl-lib "0.5"))
;; Keywords: lisp, tools, convenience
;; URL: https://github.com/alhassy/fancy-C-x-C-e

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Evaluating a form with C-x C-e (`eval-last-sexp') often warrants extra
;; behaviour *beyond* the evaluation itself ---but only when you evaluate
;; interactively, not when a file is loaded at startup.
;;
;; Three canonical examples:
;;
;;   1. `defvar' --- re-eval should also reset the variable's value (like
;;      `setq' would), so you never have to remember to kill-and-restart
;;      just to see a new default take effect.  Shipped as a built-in.
;;
;;   2. `snap-define-fixture' / `snap-define-relation' (~/snap) --- after
;;      defining a test, immediately run it.  C-u updates the snapshot.
;;
;;   3. `actionable-query-defview' (~/actionable-query) --- after defining a
;;      view, open its buffer so you can see what you just built.
;;
;; This package provides a single macro, `define-C-x-C-e-extension', that
;; lets any package register such behaviour in one readable declaration:
;;
;;   (define-C-x-C-e-extension defvar (name value _docs)
;;     "After C-x C-e on a defvar, also set the variable."
;;     (when value
;;       (if current-prefix-arg
;;           (message "%s → %s" name (symbol-value name))
;;         (set name (eval value)))))
;;
;; Extensions fire *after* normal eval, *only* during interactive use
;; (`load-file-name' is nil).  `current-prefix-arg' is available inside
;; the body for C-u branching.
;;
;; For cases that need the full sexp (e.g., to call `macroexpand-1'),
;; the lower-level `fancy-C-x-C-e-register' accepts a 1-arg lambda
;; that receives the entire form including its head.
;;
;; Prefix-arg ladder for `C-x C-e':
;;
;;   Keystroke            Raw prefix   Behaviour
;;   ─────────────────────────────────────────────────────────────────────
;;   C-x C-e              nil          Eval sexp before point  ← you are here
;;   C-u 0 C-x C-e        0            Eval + insert result into buffer
;;   C-u C-u C-x C-e      (16)         Smart-overlay: macrostep on macro calls
;;   C-u - C-x C-e        '-           Eval nearest sexp to point (inner-sexp)
;;   C-u -N C-x C-e       -N           Eval enclosing list N levels up
;;
;; Inspired by rsw-elisp's `defvar'-reset feature, generalised.

;;; Code:

(require 'cl-lib)

(defgroup fancy-C-x-C-e nil
  "Unified interactive-eval dispatch for C-x C-e."
  :group 'lisp
  :prefix "fancy-C-x-C-e-")

;;; ─── Registry ────────────────────────────────────────────────────────────────

(defvar fancy-C-x-C-e--registry (make-hash-table :test 'eq)
  "Internal registry for `fancy-C-x-C-e'.
Keys are form-head symbols.  Values are 1-arg functions that receive the
full sexp (including the head) and perform the extension's side effect.
Set via `define-C-x-C-e-extension' (high-level) or
`fancy-C-x-C-e-register' (low-level).")

(defvar fancy-C-x-C-e--names (make-hash-table :test 'eq)
  "Reverse map: extension name symbol → form-head symbol.
Populated by `define-C-x-C-e-extension' when a `:named NAME' clause
is present; consumed by `undefine-C-x-C-e-extension'.
When the extension is a catch-all (`(&any VAR)' head), the value stored
here is the keyword `:catch-all' rather than a real form-head symbol.")

(defvar fancy-C-x-C-e--catch-all nil
  "The catch-all extension, or nil.
Set by `define-C-x-C-e-extension' when FORM-HEAD is `(&any VAR)'.
Value is a cons `(HEAD-VAR . BODY-FN)': HEAD-VAR is the symbol the user
wrote in the `(&any ...)' pattern (used only for documentation); BODY-FN
is a 1-arg lambda that receives the full sexp and binds HEAD-VAR to
`(car form)' before running the body.

Only one catch-all exists at a time; re-registering replaces it, exactly
as re-registering a specific head replaces that entry.")

(defvar fancy-C-x-C-e-value nil
  "The return value of the most recent `eval-last-sexp', bound during extension bodies.
Analogous to `current-prefix-arg': available as a free variable inside
any `define-C-x-C-e-extension' body or `fancy-C-x-C-e-register' lambda
without needing to be declared or passed explicitly.

By way of example, show the result in an overlay that vanishes the
moment the user moves point:

  ;; Eval (+ 1 2) to see the overlay: => 3
  (define-C-x-C-e-extension + (&rest _)
    (let* ((pos (point))
           (ov  (make-overlay pos pos))
           cleanup)
      (overlay-put ov 'after-string
                   (propertize (format \" => %s\" (pp-to-string fancy-C-x-C-e-value))
                               'face 'shadow))
      (setq cleanup (lambda ()
                      (when (/= (point) pos)
                        (delete-overlay ov)
                        (remove-hook 'post-command-hook cleanup :local))))
      (add-hook 'post-command-hook cleanup nil :local)))

A second use: when the return value is a nested alist (the structure
`map.el' works with), pop open a `hierarchy.el' tree browser instead of
a flat overlay.  Both packages ship with Emacs ≥ 28.1.

  ;; Eval any form returning a nested alist to see the tree browser.
  ;;
  ;; Sometimes we don't want to add extra behaviour to `C-x C-e` but
  ;; make `C-u C-u C-x C-e` have extra behaviour: Really the more \"C-u\"
  ;; one presses, the more powerful the command should be 😉
  ;; 
  (require 'hierarchy)        ;; Interactive, clickable, views of hierarchical data
  (require 'json-navigator)   ;; hierarchy.el specifically for JSON data
  
  (define-C-x-C-e-extension (&any _head) (&rest _)
    :named C-u-C-u-⇒-plist-hierarchy-viewer
    (when (and (map--plist-p fancy-C-x-C-e-value)
  	         (equal (car current-prefix-arg) 16)) ; C-u C-u
      ;; Before [C-u C-u] can take place, [C-u C-x C-e] inserts the plist, so kill it first
      (backward-sexp) (kill-sexp)
      ;; Then show the buffer with the navigatable tree
      (with-temp-buffer
        (insert (json-encode-plist fancy-C-x-C-e-value))
        (goto-char (point-min))
        (json-navigator-navigate-after-point))))
  
For a richer real-world example that uses `(&any head)' to adapt the
annotation to whatever form was just evaluated ---and invokes `macrostep'
on macro definitions when C-u is pressed--- see
`fancy-C-x-C-e--smart-overlay' defined later in this file.

The value is `nil' when `eval-last-sexp' signalled an error.")

;;; ─── Public API ──────────────────────────────────────────────────────────────

(defmacro define-C-x-C-e-extension (form-head arg-list &rest body)
  "Define extra behaviour for \\[eval-last-sexp] on forms headed by FORM-HEAD.

FORM-HEAD is either:

  SYMBOL   --- fires only when the form's head is that exact symbol.
               By way of example, `defvar' or `+'.

  (&any VAR) --- fires for *every* compound form; VAR is bound to the
               actual head symbol inside the body.  Only one catch-all
               extension exists at a time; re-registering replaces it.

ARG-LIST destructures the *arguments* of the form (everything after the
head).  For (defvar NAME VALUE DOCSTRING), use (name value docs).
ARG-LIST may be shorter than the actual form ---trailing positions
receive nil.  Prefix individual symbols with _ to suppress
`unused-variable' warnings for unneeded positions.

BODY has an optional shape:

  (define-C-x-C-e-extension defvar (name value _docs)
    [:named EXTENSION-NAME]
    [\"Docstring describing this extension.\"]
    BODY-FORMS...)

`:named EXTENSION-NAME' --- if present, records NAME as an alias so
  `(undefine-C-x-C-e-extension EXTENSION-NAME)' removes the extension
  without needing to know FORM-HEAD.

An optional docstring (string literal following `:named' or ARG-LIST)
  documents the extension.  It is stored as the lambda's docstring.

BODY runs *after* the normal `eval-last-sexp' completes.  ARG-LIST
bindings are in scope.  `fancy-C-x-C-e-value' holds the return value
of `eval-last-sexp' (nil on error).  `current-prefix-arg' is available
so BODY can branch on whether C-u was pressed.

When both a specific-head and a `(&any VAR)' extension match the same
form, the specific-head extension fires first, the catch-all after.

Extensions are suppressed when `load-file-name' is non-nil ---i.e.,
when a file is being loaded at startup via `load', `require', or
`org-babel-load-file'.  They only fire during interactive eval.

Calling `define-C-x-C-e-extension' again for the same FORM-HEAD
replaces the prior registration.

For cases where BODY needs the entire sexp (including the head), use
`fancy-C-x-C-e-register' directly instead.

See also `undefine-C-x-C-e-extension' --- its syntax mirrors this macro
so you can prefix \"un\" to remove the extension."
  (declare (indent 2))
  ;; Parse the optional clauses at the head of BODY:
  ;;   [:named NAME] [\"docstring\"] BODY-FORMS...
  (let (ext-name docstring real-body rest)
    ;; 1. Optional :named clause.
    (setq rest body)
    (when (and (keywordp (car rest)) (eq (car rest) :named))
      (setq ext-name (cadr rest)
            rest     (cddr rest)))
    ;; 2. Optional docstring (string literal immediately following).
    (when (stringp (car rest))
      (setq docstring (car rest)
            rest      (cdr rest)))
    (setq real-body rest)
    ;; Helper: the nil-padded tail expression, shared by both branches.
    (let ((padding-expr
           `(let* ((tail (cdr --full-form--))
                   (want (length ',arg-list))
                   (have (length tail)))
              (append tail (make-list (max 0 (- want have)) nil))))
          ;; The two dynamic-variable declarations emitted at progn level
          ;; (see long comment in the exact-head branch below).
          (dynvars '((defvar fancy-C-x-C-e-value)
                     (defvar current-prefix-arg))))
      (if (and (consp form-head)
               (eq (car form-head) '&any)
               (symbolp (cadr form-head)))
          ;; ── Catch-all branch: (&any HEAD-VAR) ──────────────────────────
          ;; Register into `fancy-C-x-C-e--catch-all' instead of the hash.
          ;; HEAD-VAR is bound to (car form) when the body runs, giving the
          ;; user a handle on the actual form-head for runtime dispatch.
          (let ((head-var (cadr form-head)))
            `(progn
               ,@dynvars
               (setq fancy-C-x-C-e--catch-all
                     (cons ',head-var
                           (lambda (--full-form--)
                             ,@(when docstring (list docstring))
                             (let ((,head-var (car --full-form--)))
                               (cl-destructuring-bind ,arg-list
                                   ,padding-expr
                                 ,@real-body)))))
               ,@(when ext-name
                   `((puthash ',ext-name :catch-all
                              fancy-C-x-C-e--names)))))
        ;; ── Exact-head branch (unchanged) ──────────────────────────────
        `(progn
           ;; Re-declare the two magic free variables as dynamic here, at
           ;; the progn level rather than inside the lambda body.  A
           ;; `defvar' inside a lambda is only honoured at compile time by
           ;; the byte-compiler; in interpreted sessions ---i.e. exactly
           ;; when the user `C-x C-e's a `define-C-x-C-e-extension'
           ;; form--- it runs too late to affect how the already-created
           ;; closure resolves its free variables.  Emitting the
           ;; declarations here means they execute the moment the user
           ;; evaluates the `define-...' form, guaranteeing the symbols
           ;; are globally special before the lambda is registered.
           ;; (The top-level `defvar' in fancy-C-x-C-e.el already covers
           ;; the normal require path; these are belt-and-suspenders for
           ;; the interactive `C-x C-e' path.)
           ,@dynvars
           (fancy-C-x-C-e-register ',form-head
             (lambda (--full-form--)
               ,@(when docstring (list docstring))
               (cl-destructuring-bind ,arg-list
                   ;; Pad the tail so missing positional slots get nil
                   ;; rather than signalling a too-short list error.
                   ,padding-expr
                 ,@real-body)))
           ,@(when ext-name
               `((puthash ',ext-name ',form-head
                          fancy-C-x-C-e--names))))))))

(defmacro undefine-C-x-C-e-extension (form-head &rest _ignored)
  "Remove the C-x C-e extension for FORM-HEAD.

Syntax mirrors `define-C-x-C-e-extension': you may prefix \"un\" to an
existing definition and it just works ---the ARG-LIST, `:named', docstring,
and body forms are all accepted and silently ignored:

  ;; Had this:
  (define-C-x-C-e-extension my-macro (a b)
    :named my-pkg--ext
    \"Docstring.\"
    (do-something a b))

  ;; Undo it by prefixing un:
  (undefine-C-x-C-e-extension my-macro (a b)
    :named my-pkg--ext
    \"Docstring.\"
    (do-something a b))

FORM-HEAD may also be a `:named' alias registered via the `:named' clause,
or `(&any VAR)' to clear the catch-all extension.
In the alias case, look up the form-head via the name table and unregister it.

See also `undefine-all-C-x-C-e-extensions-for' when you have registered
multiple named extensions under the same FORM-HEAD and want to axe them all
at once."
  (cond
   ;; ── (&any VAR) syntax: clear the catch-all slot directly ─────────────
   ((and (consp form-head) (eq (car form-head) '&any))
    `(progn
       (setq fancy-C-x-C-e--catch-all nil)
       (fce--sweep-names-for :catch-all)))
   ;; ── :named alias used as first arg ───────────────────────────────────
   ((and (keywordp form-head) (eq form-head :named))
    ;; (undefine-C-x-C-e-extension :named alias-name) --- handle gracefully.
    `(let ((fh (gethash ',(car _ignored) fancy-C-x-C-e--names)))
       (when fh
         (if (eq fh :catch-all)
             (setq fancy-C-x-C-e--catch-all nil)
           (fancy-C-x-C-e-unregister fh))
         (remhash ',(car _ignored) fancy-C-x-C-e--names))))
   ;; ── Normal case: exact form-head symbol (or a :named alias) ─────────
   ;; We don't know at macro-expansion time whether FORM-HEAD is a
   ;; direct form-head or a :named alias, so we do a runtime check:
   ;; if it resolves through the names table to :catch-all, clear that
   ;; slot; otherwise treat it as an exact form-head or a normal alias.
   (t
    `(let ((fh (or (gethash ',form-head fancy-C-x-C-e--names)
                   ',form-head)))
       (if (eq fh :catch-all)
           ;; It was a :named alias for a catch-all extension.
           (progn
             (setq fancy-C-x-C-e--catch-all nil)
             (remhash ',form-head fancy-C-x-C-e--names))
         ;; Normal exact-head path.
         (fancy-C-x-C-e-unregister fh)
         (fce--sweep-names-for fh))))))

(defmacro undefine-all-C-x-C-e-extensions-for (form-head)
  "Remove every C-x C-e extension registered under FORM-HEAD.

`define-C-x-C-e-extension' replaces the prior entry when called again for
the same FORM-HEAD, so in the common single-extension-per-head case
`undefine-C-x-C-e-extension' suffices.  This macro exists for the less
common situation where a package registers several *named* extensions for
the same head over the course of a session (e.g., during iterative
development) and wants a single call to wipe the slate clean:

  (undefine-all-C-x-C-e-extensions-for my-macro)

Concretely this macro:
  1. Calls `fancy-C-x-C-e-unregister' to remove the FORM-HEAD entry from
     the main registry.
  2. Sweeps `fancy-C-x-C-e--names' and removes every alias whose value is
     FORM-HEAD, so no stale name pointers remain.

A no-op if FORM-HEAD was never registered."
  `(progn
     (fancy-C-x-C-e-unregister ',form-head)
     (fce--sweep-names-for ',form-head)))

(defun fce--sweep-names-for (sentinel)
  "Remove every entry in `fancy-C-x-C-e--names' whose value is SENTINEL."
  (let (to-delete)
    (maphash (lambda (alias fh)
               (when (eq fh sentinel)
                 (push alias to-delete)))
             fancy-C-x-C-e--names)
    (dolist (alias to-delete)
      (remhash alias fancy-C-x-C-e--names))))

(defun fancy-C-x-C-e-register (form-head body-fn)
  "Register BODY-FN as the C-x C-e extension for FORM-HEAD.

FORM-HEAD is a symbol (the car of the sexp to intercept).
BODY-FN is a 1-arg function called with the full sexp (head + args)
after normal `eval-last-sexp' completes, only during interactive eval
\(`load-file-name' is nil).  `current-prefix-arg' is naturally
available inside BODY-FN for C-u branching.  `fancy-C-x-C-e-value'
holds the return value of `eval-last-sexp' (nil on error).

Registering the same FORM-HEAD twice replaces the first registration.
See also `define-C-x-C-e-extension' for the ergonomic macro form."
  (puthash form-head body-fn fancy-C-x-C-e--registry))

(defun fancy-C-x-C-e-unregister (form-head)
  "Remove the C-x C-e extension for FORM-HEAD.
A no-op if FORM-HEAD was not registered."
  (remhash form-head fancy-C-x-C-e--registry))

(defun fancy-C-x-C-e-registered-p (form-head)
  "Return non-nil if FORM-HEAD has a registered C-x C-e extension."
  (and (gethash form-head fancy-C-x-C-e--registry) t))

(defun fancy-C-x-C-e-catch-all-p ()
  "Return non-nil if a catch-all `(&any VAR)' extension is registered."
  (and fancy-C-x-C-e--catch-all t))

;;; ─── Flash highlighting ──────────────────────────────────────────────────────
;;
;; Every interactive `C-x C-e' briefly highlights the evaluated sexp:
;;   • Success → slate-blue overlay for `fancy-C-x-C-e-flash-duration' seconds.
;;   • Error   → red overlay for `fancy-C-x-C-e-flash-error-duration' seconds.
;;
;; Hold-on-error strategy (borrowed from eval-sexp-fu): the success flash
;; starts *before* eval.  If eval signals an error we cancel the success timer,
;; sweep the overlay, and apply the error face ---so the sexp stays highlighted
;; while the error message appears in the minibuffer.
;;
;; Disable entirely with `(fancy-C-x-C-e-flash-mode -1)'.

(defface fancy-C-x-C-e-flash
  '((((class color)) (:background "slate blue"))
    (t (:inverse-video t)))
  "Face for briefly highlighting a sexp after a successful `eval-last-sexp'."
  :group 'fancy-C-x-C-e)

(defface fancy-C-x-C-e-flash-error
  '((((class color)) (:foreground "red" :bold t))
    (t (:inverse-video t)))
  "Face for highlighting a sexp when `eval-last-sexp' signals an error."
  :group 'fancy-C-x-C-e)

(defcustom fancy-C-x-C-e-flash-duration 0.15
  "Seconds to highlight a sexp after a successful `eval-last-sexp'."
  :type 'number
  :group 'fancy-C-x-C-e)

(defcustom fancy-C-x-C-e-flash-error-duration 0.3
  "Seconds to highlight a sexp after `eval-last-sexp' signals an error."
  :type 'number
  :group 'fancy-C-x-C-e)

(define-minor-mode fancy-C-x-C-e-flash-mode
  "Toggle flash-on-eval highlighting for `fancy-C-x-C-e'.
When on (the default), every interactive `eval-last-sexp' briefly highlights
the evaluated sexp using `fancy-C-x-C-e-flash' on success or
`fancy-C-x-C-e-flash-error' on error."
  :init-value t
  :global t
  :group 'fancy-C-x-C-e)

(defun fancy-C-x-C-e--flash-region (start end &optional errorp)
  "Briefly highlight START..END and return the cleanup timer (or nil if disabled).
Uses `fancy-C-x-C-e-flash-error' and `fancy-C-x-C-e-flash-error-duration'
when ERRORP is non-nil; otherwise the success face and duration.
Returns nil when `fancy-C-x-C-e-flash-mode' is off."
  (when fancy-C-x-C-e-flash-mode
    (let* ((face (if errorp 'fancy-C-x-C-e-flash-error 'fancy-C-x-C-e-flash))
           (dur  (if errorp fancy-C-x-C-e-flash-error-duration
                   fancy-C-x-C-e-flash-duration))
           (buf  (current-buffer))
           (ov   (make-overlay start end)))
      (overlay-put ov 'face     face)
      (overlay-put ov 'fce-flash t)
      (run-at-time dur nil
                   (lambda ()
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (delete-overlay ov))))))))

;;; ─── Inner-sexp navigation ───────────────────────────────────────────────────
;;
;; Negative prefix args repurpose `C-x C-e' to evaluate a *different* sexp
;; than the one immediately before point:
;;
;;   C-u -  C-x C-e  →  eval the nearest sexp to point (inner-sexp heuristic)
;;   C-u -1 C-x C-e  →  eval the immediately enclosing list (1 level up)
;;   C-u -N C-x C-e  →  eval the enclosing list N levels up
;;
;; The navigation runs inside `save-excursion' so the user's point never moves.
;; Positive and nil prefix args are unaffected.

(defun fce--inner-prefix-p (raw)
  "Return non-nil if RAW is a negative-navigation prefix arg.
Matches the symbol `- (produced by \\[universal-argument] -) and negative
integers (produced by \\[universal-argument] -N)."
  (or (eq raw '-)
      (and (integerp raw) (< raw 0))))

(defun fce--forward-inner-sexp ()
  "Move point past the sexp nearest to point.
If point is on an open-paren, word, or symbol, `forward-sexp' advances past
it.  Otherwise, compare the previous sexp boundary (by going backward then
forward) and the next sexp boundary (by going forward then backward) and snap
to whichever is on the same line as point, or whichever is closer by line
count ---ties go to the previous sexp.  Swallows `scan-error' silently."
  (condition-case nil
      (cond
       ((looking-at (rx (or (syntax open-parenthesis)
                            (syntax word)
                            (syntax symbol))))
        (forward-sexp))
       (t
        (let* ((prev-pos       (save-excursion (backward-sexp) (forward-sexp) (point)))
               (next-pos       (save-excursion (ignore-errors (forward-sexp)
                                                              (backward-sexp))
                                               (point)))
               (lines-to-prev  (count-lines prev-pos (point)))
               (lines-to-next  (count-lines (point) next-pos)))
          (cond
           ;; We're between prev and next --- pick by line proximity.
           ((and (<= prev-pos (point)) (<= (point) next-pos))
            (cond ((= lines-to-prev 0) (backward-sexp)) ; same line as prev
                  ((= lines-to-next 0))                  ; same line as next: no-op
                  ((< lines-to-prev lines-to-next)
                   (backward-sexp))                      ; closer to prev
                  ;; closer to next (or tie) → do nothing before forward-sexp
                  )
            (forward-sexp))
           (t (backward-sexp) (forward-sexp))))))
    (scan-error nil)))

(defun fce--backward-up-inner-list (steps)
  "Move point past the enclosing list STEPS levels up.
If point is already on an open-paren, that counts as one level (decrements
STEPS by 1 before climbing).  Leaves point after the enclosing list's closing
paren so `eval-last-sexp' evaluates the whole list."
  (unless steps (setq steps 1))
  (when (looking-at (rx (syntax open-parenthesis)))
    (cl-decf steps))
  (dotimes (_ steps)
    (backward-up-list))
  (forward-sexp))

(defun fce--compute-inner-target (raw)
  "Return the buffer position to evaluate for a negative prefix RAW, or nil.
RAW = `- → inner-sexp heuristic (nearest sexp).
RAW = negative integer N → enclosing list abs(N) levels up.
Returns nil if RAW is not a negative-navigation prefix, or if navigation
fails (e.g. not inside any list, malformed sexp)."
  (when (fce--inner-prefix-p raw)
    (condition-case nil
        (save-excursion
          (if (eq raw '-)
              (fce--forward-inner-sexp)
            (fce--backward-up-inner-list (abs raw)))
          (point))
      (error nil))))

;;; ─── Dispatch advice ─────────────────────────────────────────────────────────

(defun fancy-C-x-C-e--dispatch (orig-fn raw-prefix-arg &rest args)
  "Around `eval-last-sexp': navigate, flash, and fire registered extensions.

Negative RAW-PREFIX-ARG triggers inner-sexp navigation (Feature 2):
  `- (C-u -)  → eval the nearest sexp to point.
  -N (C-u -N) → eval the enclosing list N levels up.
In both cases the navigation runs inside `save-excursion' (point stays put)
and this function recurses with RAW-PREFIX-ARG = nil.

For every interactive eval (Feature 1):
  - The evaluated sexp is briefly highlighted (slate-blue on success, red on
    error).  The success flash starts *before* eval; on error it is cancelled
    and replaced by the error flash ---so the sexp stays highlighted while the
    error message appears.  Controlled by `fancy-C-x-C-e-flash-mode'.

After eval (Feature 3 / existing behaviour):
  1. Specific-head extension (keyed by form's car) fires first.
  2. Catch-all extension (`(&any VAR)') fires after, if registered.
Both fire independently; specific-head does not suppress catch-all.
Extensions are suppressed when `load-file-name' is non-nil."
  ;; ── Feature 2: negative prefix → navigate to a different sexp first. ──────
  (let ((inner-target (fce--compute-inner-target raw-prefix-arg)))
    (if inner-target
        (save-excursion
          (goto-char inner-target)
          ;; Re-enter the full dispatch (flash + extensions) at the new point,
          ;; with nil prefix so eval-last-sexp does not insert the result.
          (apply #'fancy-C-x-C-e--dispatch orig-fn nil args))
      ;; ── Normal path ─────────────────────────────────────────────────────────
      (let* (;; Feature 1: capture sexp bounds BEFORE point moves.
             ;; `flash-end' is the current point (after the sexp's close paren).
             ;; `flash-start' is where backward-sexp lands; nil on any error
             ;; (beginning of buffer, scan-error) --- flash is then skipped.
             (flash-end   (point))
             flash-start flash-timer
             ;; Peek the form in one backward-sexp pass; also sets flash-start.
             form body-fn)
        (save-excursion
          (condition-case nil
              (progn
                (backward-sexp)
                (setq flash-start (point))
                (when-let* ((f (sexp-at-point))
                            (_ (consp f)))
                  (setq form    f
                        body-fn (gethash (car f) fancy-C-x-C-e--registry))))
            (error nil)))
        ;; Feature 1: start the success flash BEFORE eval (hold-on-error).
        ;; On error we cancel this timer and apply the error face instead.
        (when (and flash-start (null load-file-name))
          (setq flash-timer
                (fancy-C-x-C-e--flash-region flash-start flash-end nil)))
        ;; ── Eval ────────────────────────────────────────────────────────────
        (let (eval-error eval-result)
          (condition-case err
              (setq eval-result (apply orig-fn raw-prefix-arg args))
            (error (setq eval-error err)))
          ;; Feature 1: on error, cancel success flash and apply error flash.
          (when (and eval-error (null load-file-name))
            (when flash-timer
              (cancel-timer flash-timer))
            (when flash-start
              (remove-overlays flash-start flash-end 'fce-flash t))
            (when flash-start
              (fancy-C-x-C-e--flash-region flash-start flash-end t)))
          ;; Existing: fire specific-head then catch-all extensions.
          ;; `fancy-C-x-C-e-value' is bound once around both calls so bodies
          ;; read the result as a free variable, same pattern as
          ;; `current-prefix-arg'.
          (when (null load-file-name)
            (let ((fancy-C-x-C-e-value eval-result))
              (when body-fn
                (funcall body-fn form))
              (when (and form fancy-C-x-C-e--catch-all)
                (funcall (cdr fancy-C-x-C-e--catch-all) form))))
          ;; Re-raise any eval error so normal error reporting still works.
          (when eval-error
            (signal (car eval-error) (cdr eval-error)))
          eval-result)))))

(advice-add #'eval-last-sexp :around #'fancy-C-x-C-e--dispatch)

;;; ─── Built-in: defvar acts like setq on C-x C-e ─────────────────────────────
;;
;; Canonical exemplar of the package: re-evaluating a `defvar' resets the
;; variable's value so the new default takes effect immediately.  Inspired
;; by rsw-elisp's feature of the same name.
;;
;; Plain C-x C-e → set the variable to the declared value.
;; C-u   C-x C-e → message the variable's current value (read-only peek).

(define-C-x-C-e-extension defvar (name value _docs)
  :named fancy-C-x-C-e--defvar
  "After \\[eval-last-sexp] on a `defvar', also set the variable's value.
With \\[universal-argument] \\[eval-last-sexp], message the current value
instead of resetting it.
Bare `(defvar VAR)' forms (no value argument) are left untouched."
  (when value
    (if current-prefix-arg
        (message "%s → %s" name (symbol-value name))
      (set name (eval value)))))

;;; ─── Built-in: quote shows the symbol's current value ───────────────────────
;;
;; `eval-last-sexp' on `'foo evaluates to the symbol `foo' itself.
;; This extension additionally messages the symbol's current value ---
;; a quick read-only peek without reaching for M-:.

(define-C-x-C-e-extension quote (body)
  :named fancy-C-x-C-e--quote
  "After \\[eval-last-sexp] on a quoted symbol `'VAR, message its value.
Only fires when the quoted form is a plain symbol (not a list or number).
By way of example, `C-x C-e' after `'fill-column' messages
`fill-column → 72'.

Uses `symbol-value' (not `eval') deliberately: `eval' would recurse
into special-form heads such as `quote' itself, whereas `symbol-value'
safely retrieves the variable binding without further evaluation."
  (when (symbolp body)
    (message "%s → %s" body (symbol-value body))))

;;; ─── Built-in: smart overlay for every form ─────────────────────────────────
;;
;; Annotates the result of any `C-x C-e' with a transient overlay.  The label
;; adapts to the form's head:
;;
;;   defun / defsubst / cl-defun           →  ;;defun/N   (N = arity)
;;   defmacro / cl-defmacro (plain)        →  ;;defmacro/N
;;   any macro call M (C-u C-x C-e)        →  opens macrostep on the call site
;;   defvar / defcustom / setq / …         →  ;;setq → TYPE
;;   anything else                          →  ;;=> VALUE
;;
;; "Any macro call" means `(macrop head)' is true ---covers defmacro,
;; cl-defmacro, when, unless, use-package, defun (yes, it's a macro in
;; some Emacsen), and every user-defined macro.
;;
;; Requires `macrostep' (https://github.com/emacsorphanage/macrostep) for the
;; C-u expansion feature; degrades gracefully to the value overlay when absent.
;;
;; The overlay vanishes the moment the user moves point.

(define-C-x-C-e-extension (&any head) (&rest _)
  :named fancy-C-x-C-e--smart-overlay
  "Annotate every `eval-last-sexp' result with a transient overlay.
The annotation adapts to the form's head symbol (available as `head'):
function/macro definitions show arity; variable-setting forms show the
result type; everything else shows the printed value.

With \\[universal-argument] \\[universal-argument] (C-u C-u), any macro
call opens a `macrostep' visual expansion at the call site ---regardless
of which macro is involved.  C-u alone is left free for per-extension use
\(e.g., `defvar' uses it to peek the current value)."
  (let* ((double-prefix (equal current-prefix-arg 16)) ; C-u C-u
         (label
          (cond
           ;; C-u C-u on any macro call → macrostep expansion.
           ((and double-prefix
                 (symbolp head)
                 (macrop head)
                 (require 'macrostep nil :noerror))
            ;; `macrostep-expand' wants point inside the form; step back
            ;; past the closing paren and enter just inside the open paren.
            (save-excursion
              (backward-sexp)
              (forward-char))             ; land just inside the opening paren
            (macrostep-expand)
            nil)                          ; no overlay ---macrostep takes over
           ;; Defining forms: show arity (N = length of arg-list, 3rd element).
           ((memq head '(defun defsubst cl-defun defmacro cl-defmacro))
            (format " ;;%s/%s" head (length (nth 2 --full-form--))))
           ((memq head '(defvar defcustom setq setq-default))
            (format " ;;%s → %s" head (type-of fancy-C-x-C-e-value)))
           (t
            (format " ;;=> %s" (pp-to-string fancy-C-x-C-e-value))))))
    ;; `label' is nil when macrostep was invoked; no overlay needed then.
    (when label
      (let* ((pos (point))
             (ov  (make-overlay pos pos))
             cleanup)
        (overlay-put ov 'after-string (propertize label 'face 'shadow))
        (overlay-put ov 'fce-demo t)
        (setq cleanup (lambda ()
                        (when (/= (point) pos)
                          (delete-overlay ov)
                          (remove-hook 'post-command-hook cleanup :local))))
        (add-hook 'post-command-hook cleanup nil :local)))))

(provide 'fancy-C-x-C-e)
;;; fancy-C-x-C-e.el ends here
