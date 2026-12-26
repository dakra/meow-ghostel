;;; meow-ghostel-test.el --- Tests for meow-ghostel -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs --batch -Q -L ~/.cache/meow -L path/to/ghostel/lisp -L . \
;;     -l ert -l test/meow-ghostel-test.el -f meow-ghostel-test-run

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'meow)
(require 'ghostel)
(require 'meow-ghostel)

;; Batch Emacs starts with `transient-mark-mode' off, but meow's
;; selection model (and `region-active-p') requires it — as in any
;; interactive session.
(transient-mark-mode 1)

;; -----------------------------------------------------------------------
;; Helpers: set up a ghostel buffer with meow
;; -----------------------------------------------------------------------

(defun meow-ghostel-test--insert (&rest args)
  "Insert ARGS as renderer-owned test setup text.
`inhibit-modification-hooks' keeps ghostel's insert-forwarding hook off
the text: it treats a foreign insertion as user input, deleting it from
the buffer and sending it to the PTY."
  (let ((inhibit-read-only t)
        (inhibit-modification-hooks t))
    (apply #'insert args)))

(defun meow-ghostel-test--live-process ()
  "Return a live process to bind to `ghostel--process'.
The guard predicates call `process-live-p', so a sentinel will not do; a
pipe process is live without spawning anything.  Callers must
`delete-process' it."
  (make-pipe-process :name "meow-ghostel-test" :buffer nil :noquery t))

(defun meow-ghostel-test--go-live (proc)
  "Bind PROC as the buffer's terminal process and sync the read-only state.
In a live terminal-input mode ghostel clears `buffer-read-only' (older
releases instead held a buffer-local `inhibit-read-only'), so fixtures
must sync it to reproduce the buffer state meow commands actually run
against."
  (setq-local ghostel--process proc)
  (cond ((fboundp 'ghostel--sync-read-only)
         (ghostel--sync-read-only))
        ((fboundp 'ghostel--sync-inhibit-read-only)
         (ghostel--sync-inhibit-read-only))))

(defmacro meow-ghostel-test--with-buffer (rows cols text &rest body)
  "Create a ghostel buffer with ROWS x COLS, feed TEXT, render, then run BODY.
The buffer has meow-mode and `meow-ghostel-mode' active.  The variable
`term' is bound to the terminal handle.  Requires the native module;
without it the test is skipped (e.g. CI's elisp-only `test-meow' job)."
  (declare (indent 3) (debug t))
  `(progn
     (skip-unless (fboundp 'ghostel--new))
     (let* ((ghostel-max-scrollback 100)
            (buf (ghostel--create " *meow-ghostel-test*" nil ,rows ,cols))
            (term (buffer-local-value 'ghostel--term buf))
            (proc (meow-ghostel-test--live-process)))
       (unwind-protect
           (with-current-buffer buf
             (meow-ghostel-test--go-live proc)
             (ghostel--write-vt term ,text)
             (meow-mode 1)
             (meow-ghostel-mode 1)
             (let ((inhibit-read-only t)
                   (inhibit-modification-hooks t))
               (ghostel--redraw term t))
             (cl-macrolet ((insert (&rest args)
                             `(meow-ghostel-test--insert ,@args)))
               ,@body))
         (delete-process proc)
         (when (buffer-live-p buf)
           (kill-buffer buf))))))

(defmacro meow-ghostel-test--with-meow-buffer (&rest body)
  "Set up a ghostel buffer with meow active (no native module).
The buffer carries a fake term handle and a live pipe process so the
guard predicates and the read-only sync see a live main-screen
terminal; `ghostel--alt-screen-p' is stubbed to nil around BODY (tests
rebind it for alt-screen cases)."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (ghostel-mode)
     ;; Mock tests don't go through `ghostel--resize', so
     ;; `ghostel--term-rows' stays nil by default.  Pick a value large
     ;; enough that the viewport covers whatever text a mock test
     ;; `insert's — the scrollback-offset computation then collapses to
     ;; zero.
     (setq-local ghostel--term-rows 100)
     ;; A term handle must exist before the read-only sync below:
     ;; `ghostel--sync-read-only' reads it, and syncing without one
     ;; reproduces the dead-terminal barrier instead of the live
     ;; writable render.  Tests may still override it in BODY.
     (setq-local ghostel--term 'fake)
     (let ((proc (meow-ghostel-test--live-process)))
       (unwind-protect
           ;; The fake handle must never reach the native predicate
           ;; (`wrong-type-argument user-ptrp' with the module loaded).
           (cl-letf (((symbol-function 'ghostel--alt-screen-p)
                      (lambda (&rest _) nil)))
             (meow-ghostel-test--go-live proc)
             (meow-mode 1)
             (meow-ghostel-mode 1)
             (cl-macrolet ((insert (&rest args)
                             `(meow-ghostel-test--insert ,@args)))
               ,@body))
         (delete-process proc)))))

(defmacro meow-ghostel-test--with-input-fixture (prompt input &rest body)
  "Set up a mock terminal buffer with PROMPT (carrying `ghostel-prompt')
followed by INPUT, with `ghostel--cursor-char-pos' positioned at the
end of INPUT.  Runs BODY in the buffer in meow NORMAL state.

Mocks the terminal handle and viewport so the input-region helpers can
derive prompt boundaries and viewport rows without a native module."
  (declare (indent 2))
  `(let ((buf (generate-new-buffer " *meow-ghostel-test-input*"))
         (proc (meow-ghostel-test--live-process)))
     (unwind-protect
         (with-current-buffer buf
           (ghostel-mode)
           (let ((inhibit-read-only t)
                 (inhibit-modification-hooks t))
             (insert (propertize ,prompt 'ghostel-prompt t))
             (insert ,input))
           (setq ghostel--term 'fake)
           (setq ghostel--term-rows 1)
           (setq ghostel--cursor-char-pos (point))
           (setq ghostel--cursor-pos (cons (current-column) 0))
           (meow-ghostel-test--go-live proc)
           (meow-mode 1)
           (meow-ghostel-mode 1)
           (meow--switch-state 'normal)
           (cl-letf (((symbol-function 'ghostel--alt-screen-p)
                      (lambda (&rest _) nil)))
             ,@body))
       (delete-process proc)
       (kill-buffer buf))))

(defmacro meow-ghostel-test--with-cursor-fixture (prompt typed trail &rest body)
  "Mock terminal: PROMPT (`ghostel-prompt') + TYPED (`ghostel-input') + TRAIL,
with `ghostel--cursor-char-pos' at the TYPED/TRAIL boundary so TRAIL
occupies cells to the right of the cursor.  Runs BODY in NORMAL state
with the terminal mocked."
  (declare (indent 3))
  `(let ((buf (generate-new-buffer " *meow-ghostel-test-cursor*"))
         (proc (meow-ghostel-test--live-process)))
     (unwind-protect
         (with-current-buffer buf
           (ghostel-mode)
           (let ((inhibit-read-only t)
                 (inhibit-modification-hooks t))
             (insert (propertize ,prompt 'ghostel-prompt t))
             (insert (propertize ,typed 'ghostel-input t))
             (setq ghostel--cursor-char-pos (point))
             (setq ghostel--cursor-pos (cons (current-column) 0))
             (insert (propertize ,trail 'ghostel-input t)))
           (setq ghostel--term 'fake)
           (setq ghostel--term-rows 1)
           (meow-ghostel-test--go-live proc)
           (meow-mode 1)
           (meow-ghostel-mode 1)
           (meow--switch-state 'normal)
           (cl-letf (((symbol-function 'ghostel--alt-screen-p)
                      (lambda (&rest _) nil)))
             ,@body))
       (delete-process proc)
       (kill-buffer buf))))

(defmacro meow-ghostel-test--with-line-mode (input-text input-start input-end &rest body)
  "Set up a line-mode buffer for meow tests.
INPUT-TEXT is inserted; INPUT-START / INPUT-END (1-indexed positions)
become `ghostel--line-input-start' / `--line-input-end'."
  (declare (indent 3) (debug t))
  `(meow-ghostel-test--with-meow-buffer
    (setq-local ghostel--term t)
    (setq-local ghostel--input-mode 'line)
    (setq buffer-read-only nil)
    (insert ,input-text)
    (setq-local ghostel--line-input-start (copy-marker ,input-start nil))
    (setq-local ghostel--line-input-end (copy-marker ,input-end t))
    (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
      ,@body)))

(defmacro meow-ghostel-test--with-escape-stubs (alt-screen-p &rest body)
  "Run BODY with `ghostel--alt-screen-p' returning ALT-SCREEN-P
and with `ghostel--send-encoded' captured into the local list `sent'."
  (declare (indent 1) (debug t))
  `(let ((sent '()))
     (ignore sent)
     (cl-letf (((symbol-function 'ghostel--alt-screen-p)
                (lambda (_term) ,alt-screen-p))
               ((symbol-function 'ghostel--anchor-window) #'ignore)
               ((symbol-function 'ghostel--send-encoded)
                (lambda (key mods &rest _) (push (cons key mods) sent))))
       (setq-local ghostel--term t)
       ,@body)))

;; -----------------------------------------------------------------------
;; Test: mode activation
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-fixture-reproduces-live-terminal ()
  "The terminal fixtures reproduce the buffer state of a live shell.
Ghostel clears `buffer-read-only' there (foreign edits are intercepted
and forwarded to the PTY), which is what lets meow's editing commands
edit the render; without it the PTY-routing tests below would pass
against the read-only barrier instead."
  (skip-unless (fboundp 'ghostel--sync-read-only))
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (should (process-live-p ghostel--process))
    (should-not buffer-read-only))
  (meow-ghostel-test--with-meow-buffer
   (should (process-live-p ghostel--process))
   (should-not buffer-read-only)
   (should (meow-ghostel--active-p))))

(ert-deftest meow-ghostel-test-mode-activation ()
  "`meow-ghostel-mode' wires hooks, advice, remaps, and buffer-locals.
Bindings are remap-form (`[remap meow-FOO]') so whatever keys the
user's `meow-setup' picked flow through to the PTY-routed variants —
verified here by looking up the remap rather than a literal key."
  (meow-ghostel-test--with-meow-buffer
   (should meow-ghostel-mode)
   (should (memq 'meow-ghostel--insert-enter meow-insert-enter-hook))
   (should (memq 'meow-ghostel--anchor-inhibit
                 ghostel-inhibit-anchor-functions))
   (should (advice--p (advice--symbol-function 'ghostel--redraw)))
   (should (advice--p (advice--symbol-function 'ghostel--apply-cursor-style)))
   (should (eq #'meow-ghostel-kill
               (lookup-key meow-ghostel-mode-map [remap meow-kill])))
   (should (eq #'meow-ghostel-change
               (lookup-key meow-ghostel-mode-map [remap meow-change])))
   (should (eq #'meow-ghostel-escape
               (lookup-key meow-ghostel-mode-map [remap meow-insert-exit])))
   ;; Literal key bindings must NOT be present — meow has no default
   ;; layout, so a literal key would only match one user's setup.
   (should-not (lookup-key meow-ghostel-mode-map "s"))
   (should-not (lookup-key meow-ghostel-mode-map "d"))))

(ert-deftest meow-ghostel-test-mode-activation-kbd-overrides ()
  "Activation installs the buffer-local `meow--kbd-*' overrides.
Without them meow's kbd-macro commands resolve through ghostel's
semi-char map to PTY senders (`meow-next' would browse shell history,
`meow-save' would type M-w into the shell).  Each value must be a key
sequence string that resolves to the override command via
`key-binding': released meow versions feed the value straight to
`read-kbd-macro', which rejects command symbols.  The lookup here
passes NO-REMAP: at runtime command remapping still applies on top,
so e.g. `yank' resolves to `ghostel-yank' while the semi-char map is
active — the same result a real key bound to `yank' would give."
  (meow-ghostel-test--with-meow-buffer
   (dolist (override meow-ghostel--kbd-overrides)
     (should (local-variable-p (car override)))
     (let ((value (symbol-value (car override))))
       (should (stringp value))
       (should (eq (cdr override)
                   (key-binding (read-kbd-macro value) nil t)))))
   (should (local-variable-p 'meow--delete-region-function))
   (should (eq #'meow-ghostel--delete-region meow--delete-region-function))
   (should (eq #'meow-ghostel--insert meow--insert-function))))

(ert-deftest meow-ghostel-test-mode-activation-no-insert-exit-hook ()
  "`meow-ghostel-mode' does not install a `meow-insert-exit-hook'.
Point is synced on insert entry and preserved through redraws in
normal state; re-syncing on exit would overwrite the position the
user navigated to."
  (meow-ghostel-test--with-meow-buffer
   (should-not (memq 'meow-ghostel--insert-exit meow-insert-exit-hook))))

(ert-deftest meow-ghostel-test-mode-deactivation ()
  "`meow-ghostel-mode' cleans up hooks and buffer-locals on deactivation."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-mode -1)
   (should-not meow-ghostel-mode)
   (should-not (memq 'meow-ghostel--insert-enter meow-insert-enter-hook))
   (should-not (memq 'meow-ghostel--cancel-stale-selection
                     meow-insert-exit-hook))
   (should-not (memq 'meow-ghostel--anchor-inhibit
                     ghostel-inhibit-anchor-functions))
   (dolist (override meow-ghostel--kbd-overrides)
     (should-not (local-variable-p (car override))))
   (should-not (local-variable-p 'meow--delete-region-function))
   (should-not (local-variable-p 'meow--insert-function))
   ;; The global defaults are intact.
   (should (equal "C-n" meow--kbd-forward-line))
   (should (eq #'delete-region meow--delete-region-function))))

(ert-deftest meow-ghostel-test-selection-inhibits-mark-copy-mode ()
  "Activating the mark must not flip ghostel into copy mode.
`ghostel-mode' wires `ghostel--mark-activated' onto `activate-mark-hook',
which (for vanilla users) switches semi-char -> copy mode when the mark
activates.  Every meow selection command activates the mark, so without
suppression the first `meow-mark-word' would flip the buffer to copy
mode before the PTY-aware commands can run."
  (meow-ghostel-test--with-meow-buffer
   (should (eq ghostel--input-mode 'semi-char))
   (should (memq #'ghostel--mark-activated activate-mark-hook))
   (should (local-variable-p 'ghostel-mark-activation-input-mode))
   (should (null ghostel-mark-activation-input-mode))
   (let (copied)
     (cl-letf (((symbol-function 'ghostel-copy-mode)
                (lambda (&rest _) (setq copied t))))
       (ghostel--mark-activated)
       (should-not copied)
       (let ((ghostel-mark-activation-input-mode 'copy))
         (ghostel--mark-activated)
         (should copied))))))

(ert-deftest meow-ghostel-test-disable-restores-mark-activation ()
  "Disabling `meow-ghostel-mode' restores ghostel's read-only mode switches."
  (meow-ghostel-test--with-meow-buffer
   (meow--switch-state 'normal)
   (let ((vars '(ghostel-mark-activation-input-mode
                 ghostel-prompt-navigation-input-mode
                 ghostel-point-leave-input-mode)))
     (dolist (var vars)
       (should (local-variable-p var))
       (should-not (symbol-value var)))
     (meow-ghostel-mode -1)
     (dolist (var vars)
       (should-not (local-variable-p var)))
     (meow--switch-state 'insert)
     (meow--switch-state 'normal)
     (should-not (local-variable-p 'ghostel-point-leave-input-mode)))))

;; -----------------------------------------------------------------------
;; Test: read-only input modes (copy / Emacs mode)
;; -----------------------------------------------------------------------

(defmacro meow-ghostel-test--with-readonly-fixture (&rest body)
  "Run BODY in normal state in a mock buffer holding \"$ echo hello\".
The cursor is at column 2; `sent' collects the keys sent to the terminal."
  (declare (indent 0) (debug t))
  `(meow-ghostel-test--with-meow-buffer
    (insert "$ echo hello")
    (let ((sent nil))
      (ignore sent)
      (cl-letf (((symbol-function 'ghostel--invalidate) #'ignore)
                ((symbol-function 'ghostel--anchor-window) #'ignore)
                ((symbol-function 'ghostel-force-redraw) #'ignore)
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'ghostel--send-encoded)
                 (lambda (key &rest _) (push key sent)))
                (ghostel--cursor-pos '(2 . 0)))
        (meow--switch-state 'normal)
        ,@body))))

(ert-deftest meow-ghostel-test-readonly-switches-follow-state ()
  "Only normal and motion state keep prompt jumps and landings in semi-char."
  (meow-ghostel-test--with-meow-buffer
   (dolist (state '(insert normal insert motion keypad normal))
     (meow--switch-state state)
     (let ((browsing (and (memq state '(normal motion)) t)))
       (should (eq browsing (local-variable-p
                             'ghostel-prompt-navigation-input-mode)))
       (should (eq browsing (local-variable-p
                             'ghostel-point-leave-input-mode)))))
   (meow-mode -1)
   (should-not (local-variable-p 'ghostel-point-leave-input-mode))))

(ert-deftest meow-ghostel-test-insert-entry-exits-read-only-mode ()
  "Insert-state entry leaves every read-only mode for the pre-read-only mode."
  (dolist (enter '((ghostel-copy-mode)
                   (ghostel-emacs-mode)
                   (ghostel-emacs-mode ghostel-copy-mode)))
    (meow-ghostel-test--with-readonly-fixture
      (mapc #'funcall enter)
      (should (memq ghostel--input-mode '(copy emacs)))
      (call-interactively #'meow-ghostel-insert)
      (should (meow-insert-mode-p))
      (should (eq ghostel--input-mode 'semi-char)))))

(ert-deftest meow-ghostel-test-insert-entry-from-copy-mode-keeps-column ()
  "Insert entry from copy mode drives the cursor to point's column."
  (meow-ghostel-test--with-readonly-fixture
    (ghostel-copy-mode)
    (move-to-column 7)
    (call-interactively #'meow-ghostel-insert)
    (should (eq ghostel--input-mode 'semi-char))
    (should (equal sent (make-list 5 "right")))))

(ert-deftest meow-ghostel-test-insert-entry-from-copy-mode-clamps-to-input ()
  "A kept column inside the prompt moves to the input start."
  (meow-ghostel-test--with-readonly-fixture
    (setq-local ghostel--cursor-char-pos 8)
    (cl-letf ((ghostel--cursor-pos '(7 . 0)))
      (ghostel-copy-mode)
      (move-to-column 1)
      (call-interactively #'meow-ghostel-insert)
      (should (= (point) 3))
      (should (equal sent (make-list 5 "left"))))))

(ert-deftest meow-ghostel-test-insert-entry-from-copy-mode-prompt-at-cursor ()
  "A prompt run ending at the cursor does not clamp the kept column.
On a shell that marks typed text as prompt the column lies in the input."
  (meow-ghostel-test--with-input-fixture "> echo hello" ""
    (let (sent)
      (cl-letf (((symbol-function 'ghostel--invalidate) #'ignore)
                ((symbol-function 'ghostel--anchor-window) #'ignore)
                ((symbol-function 'ghostel-force-redraw) #'ignore)
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'ghostel--send-encoded)
                 (lambda (key &rest _) (push key sent))))
        (ghostel-copy-mode)
        (move-to-column 4)
        (call-interactively #'meow-ghostel-insert))
      (should (eq ghostel--input-mode 'semi-char))
      (should (= 5 (point)))
      (should (equal sent (make-list 8 "left"))))))

(ert-deftest meow-ghostel-test-insert-entry-from-copy-mode-no-prompt-keeps-column ()
  "Without a detected prompt the kept column is not clamped to the cursor."
  (meow-ghostel-test--with-readonly-fixture
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (erase-buffer)
      (insert "long-wrapped tail"))
    (setq-local ghostel--cursor-char-pos 18)
    (cl-letf ((ghostel--cursor-pos '(17 . 0)))
      (ghostel-copy-mode)
      (move-to-column 3)
      (call-interactively #'meow-ghostel-insert)
      (should (equal sent (make-list 14 "left"))))))

(ert-deftest meow-ghostel-test-insert-entry-from-copy-mode-off-row ()
  "Off the cursor row, insert entry from copy mode lands on the cursor."
  (meow-ghostel-test--with-readonly-fixture
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (goto-char (point-min))
      (insert "old output\n"))
    (cl-letf ((ghostel--cursor-pos '(2 . 1)))
      (ghostel-copy-mode)
      (goto-char (point-min))
      (call-interactively #'meow-ghostel-insert)
      (should (eq ghostel--input-mode 'semi-char))
      (should (equal (cons (current-column) (1- (line-number-at-pos)))
                     ghostel--cursor-pos))
      (should-not sent))))

(ert-deftest meow-ghostel-test-search-landing-stays-semi-char ()
  "Point leaving the input keeps semi-char in normal state, not in insert."
  (meow-ghostel-test--with-readonly-fixture
    (setq-local ghostel--cursor-char-pos 3)
    (goto-char 8)
    (ghostel-maybe-leave-input)
    (should (eq ghostel--input-mode 'semi-char))
    (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
      (meow--switch-state 'insert))
    (goto-char 8)
    (ghostel-maybe-leave-input)
    (should (eq ghostel--input-mode 'copy))
    (should (meow-normal-mode-p))))

(ert-deftest meow-ghostel-test-prompt-navigation-stays-semi-char ()
  "Prompt jumps keep semi-char in normal state; from insert, enter copy mode."
  (meow-ghostel-test--with-readonly-fixture
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (erase-buffer)
      (insert (propertize "$ " 'ghostel-prompt t) "ls\nfoo\n"
              (propertize "$ " 'ghostel-prompt t)))
    (ghostel-previous-prompt)
    (should (= (point) 3))
    (should (eq ghostel--input-mode 'semi-char))
    (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
      (meow--switch-state 'insert))
    (ghostel-next-prompt)
    (should (eq ghostel--input-mode 'copy))
    (should (meow-normal-mode-p))))

(ert-deftest meow-ghostel-test-readonly-entry-leaves-insert-state ()
  "Entering a read-only mode from insert state lands in normal state."
  (dolist (enter '(ghostel-copy-mode ghostel-emacs-mode))
    (meow-ghostel-test--with-readonly-fixture
      (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
        (meow--switch-state 'insert))
      (funcall enter)
      (should (memq ghostel--input-mode '(copy emacs)))
      (should (meow-normal-mode-p))))
  (meow-ghostel-test--with-readonly-fixture
    (meow--switch-state 'motion)
    (ghostel-copy-mode)
    (should (meow-motion-mode-p))))

(ert-deftest meow-ghostel-test-readonly-entry-keeps-region ()
  "Entering copy mode from insert state keeps the region that triggered it.
Leaving insert state would otherwise select from `meow--insert-pos'."
  (meow-ghostel-test--with-readonly-fixture
    (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
      (meow--switch-state 'insert))
    (setq-local meow--insert-pos 13)
    (let ((meow-select-on-insert t)
          (meow-select-on-append t)
          (meow-select-on-change t))
      (goto-char 8)
      (push-mark 3 t t)
      (ghostel-copy-mode)
      (should (meow-normal-mode-p))
      (should (= 3 (mark t)))
      (should (= 8 (point))))))

(ert-deftest meow-ghostel-test-open-from-copy-mode-leaves-it ()
  "The open commands leave copy mode and target the input edges.
The vanilla commands must not run there: after insert entry has left
copy mode, `meow-open-below' sends RET and `meow-open-above' a newline."
  (dolist (case '((meow-ghostel-open-below meow-open-below 13)
                  (meow-ghostel-open-below-visual meow-open-below-visual 13)
                  (meow-ghostel-open-above meow-open-above 3)
                  (meow-ghostel-open-above-visual meow-open-above-visual 3)))
    (meow-ghostel-test--with-readonly-fixture
      (setq-local ghostel--cursor-char-pos 13)
      (cl-letf ((ghostel--cursor-pos '(12 . 0)))
        (ghostel-copy-mode)
        (goto-char 8)
        (let ((vanilla nil) (target nil))
          (cl-letf (((symbol-function (nth 1 case))
                     (lambda (&rest _) (interactive) (setq vanilla t)))
                    ((symbol-function 'meow-ghostel-goto-input-position)
                     (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
            (call-interactively (nth 0 case)))
          (should-not vanilla)
          (should (eq ghostel--input-mode 'semi-char))
          (should (meow-insert-mode-p))
          (should (= (nth 2 case) target))
          (should-not (member "return" sent)))))))

;; -----------------------------------------------------------------------
;; Test: vim-style word boundaries
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-word-motion-stops-at-path-components ()
  "`forward-word' visits each path component instead of the whole path."
  (meow-ghostel-test--with-meow-buffer
   (insert "cat ~/src/foo/bar.txt")
   (goto-char (point-min))
   (should (equal (cl-loop repeat 5 do (forward-thing 'word) collect (point))
                  '(4 10 14 18 22)))))

(ert-deftest meow-ghostel-test-symbol-spans-path ()
  "The symbol thing covers the whole path while the word thing covers a component."
  (meow-ghostel-test--with-meow-buffer
   (insert "cat ~/src/foo/bar.txt")
   (goto-char (point-min))
   (search-forward "bar")
   (backward-char 1)
   (let ((word (bounds-of-thing-at-point 'word))
         (sym (bounds-of-thing-at-point 'symbol)))
     (should (equal (buffer-substring (car word) (cdr word)) "bar"))
     (should (equal (buffer-substring (car sym) (cdr sym))
                    "~/src/foo/bar.txt")))
   (goto-char (point-min))
   (forward-thing 'symbol 2)
   (should (= (point) 22))))

(ert-deftest meow-ghostel-test-underscore-joins-words ()
  "Underscore is a word constituent, as in Vim's iskeyword."
  (meow-ghostel-test--with-meow-buffer
   (insert "foo_bar baz")
   (goto-char 3)
   (let ((bounds (bounds-of-thing-at-point 'word)))
     (should (equal (buffer-substring (car bounds) (cdr bounds)) "foo_bar")))))

(ert-deftest meow-ghostel-test-word-boundary-table-shape ()
  "Boundaries get symbol syntax; every printable ASCII char is word or symbol."
  (meow-ghostel-test--with-meow-buffer
   (dolist (ch '(?/ ?. ?$ ?% ?\( ?\"))
     (should (eq (char-syntax ch) ?_)))
   (should (eq (char-syntax ?_) ?w))
   (should (eq (char-syntax ?a) ?w))
   (should (eq (char-syntax ?\s) ?\s))
   (with-syntax-table meow-ghostel-syntax-table
     (cl-loop for ch from ?! to ?~
              do (should (memq (char-syntax ch) '(?w ?_)))))))

(ert-deftest meow-ghostel-test-word-boundaries-install-restore ()
  "Enable installs the meow table, disable restores the previous one exactly."
  (meow-ghostel-test--with-meow-buffer
   (should (eq (syntax-table) meow-ghostel-syntax-table))
   (should (local-variable-p 'meow-ghostel--saved-syntax-table))
   (meow-ghostel-mode -1)
   (should (eq (syntax-table) ghostel-mode-syntax-table))
   (should-not (local-variable-p 'meow-ghostel--saved-syntax-table))
   ;; Double enable must not record the meow table as "previous".
   (meow-ghostel-mode 1)
   (meow-ghostel-mode 1)
   (meow-ghostel-mode -1)
   (should (eq (syntax-table) ghostel-mode-syntax-table))
   (meow-ghostel-mode -1)
   (should (eq (syntax-table) ghostel-mode-syntax-table))))

(ert-deftest meow-ghostel-test-word-boundaries-non-ghostel-buffer ()
  "The table is only installed in `ghostel-mode' buffers."
  (with-temp-buffer
    (let ((before (syntax-table)))
      (unwind-protect
          (progn
            (meow-ghostel-mode 1)
            (should (eq (syntax-table) before))
            (should-not meow-ghostel--saved-syntax-table))
        (meow-ghostel-mode -1)))))

(ert-deftest meow-ghostel-test-word-boundaries-opt-out ()
  "nil keeps `ghostel-mode-syntax-table' installed."
  (let ((meow-ghostel-word-boundaries nil))
    (meow-ghostel-test--with-meow-buffer
     (should (eq (syntax-table) ghostel-mode-syntax-table))
     (should-not meow-ghostel--saved-syntax-table))))

(ert-deftest meow-ghostel-test-word-boundaries-plain-setq-realizes ()
  "A value set without `:set' is realized when the mode installs the table."
  (unwind-protect
      (let ((meow-ghostel-word-boundaries "/"))
        (meow-ghostel-test--with-meow-buffer
         (should (eq (char-syntax ?/) ?_))
         (should (eq (char-syntax ?.) ?w))))
    ;; The shared table was realized from "/"; put the default back.
    (meow-ghostel--realize-word-boundaries meow-ghostel-word-boundaries)))

(ert-deftest meow-ghostel-test-word-boundaries-live-customization ()
  "`customize-set-variable' re-realizes and reinstalls in live buffers."
  (unwind-protect
      (meow-ghostel-test--with-meow-buffer
       (should (eq (char-syntax ?.) ?_))
       (customize-set-variable 'meow-ghostel-word-boundaries "/")
       (should (eq (syntax-table) meow-ghostel-syntax-table))
       (should (eq (char-syntax ?.) ?w))
       (customize-set-variable 'meow-ghostel-word-boundaries nil)
       (should (eq (syntax-table) ghostel-mode-syntax-table))
       (custom-reevaluate-setting 'meow-ghostel-word-boundaries)
       (should (eq (syntax-table) meow-ghostel-syntax-table))
       (should (eq (char-syntax ?.) ?_)))
    (custom-reevaluate-setting 'meow-ghostel-word-boundaries)
    (put 'meow-ghostel-word-boundaries 'customized-value nil)
    (put 'meow-ghostel-word-boundaries 'theme-value nil)))

(ert-deftest meow-ghostel-test-word-boundaries-non-ascii-inherited ()
  "Non-ASCII syntax comes from `ghostel-mode-syntax-table'."
  (meow-ghostel-test--with-meow-buffer
   (should (eq (char-syntax ?│) ?.))
   (should (eq (char-syntax ?é) ?w))))

(ert-deftest meow-ghostel-test-advice-survives-disable-in-other-buffer ()
  "Global advice survives one buffer disabling the mode.
The advice is global but the mode is buffer-local; `advice-remove'
during disable must wait until the LAST `meow-ghostel-mode' buffer
is gone."
  (let ((a (generate-new-buffer " *meow-ghostel-test-advice-a*"))
        (b (generate-new-buffer " *meow-ghostel-test-advice-b*")))
    (unwind-protect
        (progn
          (with-current-buffer a
            (ghostel-mode)
            (setq-local ghostel--term-rows 100)
            (meow-mode 1)
            (meow-ghostel-mode 1))
          (with-current-buffer b
            (ghostel-mode)
            (setq-local ghostel--term-rows 100)
            (meow-mode 1)
            (meow-ghostel-mode 1))
          (should (advice-member-p #'meow-ghostel--around-redraw
                                   'ghostel--redraw))
          (with-current-buffer a (meow-ghostel-mode -1))
          (should (advice-member-p #'meow-ghostel--around-redraw
                                   'ghostel--redraw))
          (should (advice-member-p #'meow-ghostel--override-cursor-style
                                   'ghostel--apply-cursor-style))
          (should (advice-member-p
                   #'meow-ghostel--deactivate-repainted-region-p
                   'ghostel--deactivate-repainted-region))
          (with-current-buffer b (meow-ghostel-mode -1))
          (should-not (advice-member-p #'meow-ghostel--around-redraw
                                       'ghostel--redraw))
          (should-not (advice-member-p
                       #'meow-ghostel--deactivate-repainted-region-p
                       'ghostel--deactivate-repainted-region))
          (should-not (advice-member-p #'meow-ghostel--override-cursor-style
                                       'ghostel--apply-cursor-style)))
      (when (buffer-live-p a) (kill-buffer a))
      (when (buffer-live-p b) (kill-buffer b)))))

(ert-deftest meow-ghostel-test-command-remapping-dispatch ()
  "`command-remapping' resolves meow commands to the PTY variants.
Meow's state keymaps live in `emulation-mode-map-alists' (above
minor-mode maps), but they bind no `[remap meow-*]' entries, so the
remaps in our ordinary minor-mode map still apply at dispatch time."
  (meow-ghostel-test--with-meow-buffer
   (meow--switch-state 'normal)
   (should (eq #'meow-ghostel-kill (command-remapping 'meow-kill)))
   (should (eq #'meow-ghostel-change (command-remapping 'meow-change)))
   (should (eq #'meow-ghostel-yank (command-remapping 'meow-yank)))
   ;; Alias symbols need their own remap entries: a key bound to
   ;; `meow-delete' (qwerty `d', an alias for `meow-C-d') only matches a
   ;; remap of the alias symbol itself.
   (should (eq #'meow-ghostel-C-d (command-remapping 'meow-delete)))
   (should (eq #'meow-ghostel-backspace
               (command-remapping 'meow-backward-delete)))
   (meow--switch-state 'insert)
   (should (eq #'meow-ghostel-escape (command-remapping 'meow-insert-exit)))))

;; -----------------------------------------------------------------------
;; Test: initial-state defcustom
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-initial-state-load-applied ()
  "Loading meow-ghostel registers the initial state in `meow-mode-state-list'."
  (should (eq meow-ghostel-initial-state
              (alist-get 'ghostel-mode meow-mode-state-list))))

(ert-deftest meow-ghostel-test-initial-state-custom-set-updates-registry ()
  "Setting the defcustom through custom updates `meow-mode-state-list'."
  (let ((orig meow-ghostel-initial-state))
    (unwind-protect
        (progn
          (customize-set-variable 'meow-ghostel-initial-state 'normal)
          (should (eq 'normal (alist-get 'ghostel-mode meow-mode-state-list))))
      (customize-set-variable 'meow-ghostel-initial-state orig))))

(ert-deftest meow-ghostel-test-initial-state-applied-on-meow-enable ()
  "Enabling meow in a ghostel buffer starts in the configured state."
  (with-temp-buffer
    (ghostel-mode)
    (setq-local ghostel--term-rows 100)
    (meow-mode 1)
    (should (eq meow-ghostel-initial-state meow--current-state))))

;; -----------------------------------------------------------------------
;; Test: around-redraw point and selection policy
;; -----------------------------------------------------------------------

(defun meow-ghostel-test--scroll-output (lines)
  "Return a `ghostel--redraw' stand-in that draws LINES rows of output.
Like an inline program, it inserts them above the cursor's row and moves
the cursor down with them; point keeps its buffer position.  Returns t."
  (lambda (&rest _)
    (let ((pt (point)))
      (goto-char (meow-ghostel--cursor-bol))
      (meow-ghostel-test--insert (apply #'concat (make-list lines "out\n")))
      (goto-char pt))
    (setq ghostel--cursor-char-pos (+ ghostel--cursor-char-pos (* 4 lines)))
    t))

(defmacro meow-ghostel-test--with-status-rows (&rest body)
  "Run BODY on a prompt row holding the cursor and two status rows below.
The cursor sits after \"> in\" (position 5) in normal state."
  (declare (indent 0) (debug t))
  `(meow-ghostel-test--with-meow-buffer
    (insert "> in\nstatus-1\nstatus-2\n")
    (setq-local ghostel--cursor-pos '(4 . 0))
    (setq-local ghostel--cursor-char-pos 5)
    (meow--switch-state 'normal)
    ,@body))

(ert-deftest meow-ghostel-test-around-redraw-rides-cursor-row ()
  "In normal state, point elsewhere on the cursor's row keeps its column
while output scrolls the row down."
  (meow-ghostel-test--with-status-rows
    (goto-char 3)
    (meow-ghostel--around-redraw (meow-ghostel-test--scroll-output 3) 'fake)
    (should (= 4 (line-number-at-pos)))
    (should (= 2 (current-column)))))

(ert-deftest meow-ghostel-test-around-redraw-rides-below-cursor-row ()
  "In normal state, point below the cursor's row keeps its row offset and
column while output scrolls."
  (meow-ghostel-test--with-status-rows
    (goto-char (point-min))
    (forward-line 2)
    (move-to-column 3)
    (meow-ghostel--around-redraw (meow-ghostel-test--scroll-output 3) 'fake)
    (should (= 6 (line-number-at-pos)))
    (should (looking-at-p "tus-2"))))

(ert-deftest meow-ghostel-test-around-redraw-tracks-cursor ()
  "In normal state, point parked at the cursor follows it exactly."
  (meow-ghostel-test--with-status-rows
    (goto-char 5)
    (meow-ghostel--around-redraw (meow-ghostel-test--scroll-output 2) 'fake)
    (should (= (point) ghostel--cursor-char-pos))))

(ert-deftest meow-ghostel-test-around-redraw-keeps-point-above-cursor-row ()
  "In normal state, point above the cursor's row stays where it is."
  (meow-ghostel-test--with-status-rows
    (setq-local ghostel--cursor-pos '(0 . 1))
    (setq-local ghostel--cursor-char-pos 6)
    (goto-char 3)
    (meow-ghostel--around-redraw (meow-ghostel-test--scroll-output 2) 'fake)
    (should (= 3 (point)))))

(ert-deftest meow-ghostel-test-around-redraw-keeps-point-with-selection ()
  "Point does not ride the cursor while a selection is active."
  (meow-ghostel-test--with-status-rows
    (goto-char 3)
    (push-mark 2 t t)
    (meow-ghostel--around-redraw (meow-ghostel-test--scroll-output 2) 'fake)
    (should (= 3 (point)))
    (should (region-active-p))))

(ert-deftest meow-ghostel-test-around-redraw-keeps-point-unrendered ()
  "Point does not move when the redraw did not render."
  (meow-ghostel-test--with-status-rows
    (goto-char 3)
    (meow-ghostel--around-redraw
     (lambda (&rest args)
       (apply (meow-ghostel-test--scroll-output 2) args)
       nil)
     'fake)
    (should (= 3 (point)))))

(ert-deftest meow-ghostel-test-around-redraw-snaps-point-in-insert ()
  "In insert state the redraw advice snaps point to the terminal cursor.
The temp buffer has no window, which counts as anchored/following."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
             ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
     (meow--switch-state 'insert)
     (goto-char (point-min))
     (meow-ghostel--around-redraw (lambda (&rest _) t) 'fake)
     (should (= 11 (current-column))))))

(ert-deftest meow-ghostel-test-around-redraw-restores-selection ()
  "An active region survives the repaint: the mark marker is restored
and the repaint's `deactivate-mark' is suppressed."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (meow--switch-state 'normal)
   (goto-char 6)
   (push-mark 2 t t)
   (should (region-active-p))
   (setq deactivate-mark nil)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (meow-ghostel--around-redraw
      ;; Simulate a repaint that clobbers the mark marker and requests
      ;; mark deactivation, as buffer edits do.
      (lambda (&rest _)
        (set-marker (mark-marker) (point-min))
        (setq deactivate-mark t))
      'fake))
   (should-not deactivate-mark)
   (should (= 2 (mark t)))
   (should (region-active-p))))

(ert-deftest meow-ghostel-test-repainted-region-kept-outside-insert ()
  "Ghostel may drop a repainted selection only in insert state, in
alt-screen, or without meow or the mode."
  (meow-ghostel-test--with-meow-buffer
   (meow--switch-state 'normal)
   (should-not (meow-ghostel--deactivate-repainted-region-p))
   (meow--switch-state 'motion)
   (should-not (meow-ghostel--deactivate-repainted-region-p))
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) t)))
     (should (meow-ghostel--deactivate-repainted-region-p)))
   (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
     (meow--switch-state 'insert))
   (should (meow-ghostel--deactivate-repainted-region-p))
   (meow--switch-state 'normal)
   (meow-mode -1)
   (should (meow-ghostel--deactivate-repainted-region-p))
   (meow-mode 1)
   (meow--switch-state 'normal)
   (should-not (meow-ghostel--deactivate-repainted-region-p))
   (meow-ghostel-mode -1)
   (should (meow-ghostel--deactivate-repainted-region-p))))

(ert-deftest meow-ghostel-test-around-redraw-bypassed-in-alt-screen ()
  "In alt-screen the advice defers entirely to the original."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) t))
             ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
     (meow--switch-state 'insert)
     (goto-char (point-min))
     (let ((orig-called nil))
       (meow-ghostel--around-redraw (lambda (&rest _) (setq orig-called t))
                                    'fake)
       (should orig-called)
       ;; Not snapped to the cursor: TUIs own point placement.
       (should (= (point) (point-min)))))))

(ert-deftest meow-ghostel-test-around-redraw-keeps-point-in-scrollback ()
  "In insert state with the window scrolled off the bottom, no snap.
Dragging point to the cursor would yank the viewport back each frame
while the user reads scrollback."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
             ((symbol-function 'meow-ghostel--insert-enter) #'ignore)
             ((symbol-function 'get-buffer-window) (lambda (&rest _) 'fake-win))
             ((symbol-function 'ghostel--window-anchored-p) (lambda (_) nil)))
     (meow--switch-state 'insert)
     (goto-char (point-min))
     (meow-ghostel--around-redraw (lambda (&rest _) t) 'fake)
     (should (= (point) (point-min))))))

(ert-deftest meow-ghostel-test-around-redraw-honors-anchor-veto ()
  "In insert state a `ghostel-inhibit-anchor-functions' veto blocks the snap.
The veto sees the window showing the buffer and a nil FORCE."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (let (veto-args)
     (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
               ((symbol-function 'meow-ghostel--insert-enter) #'ignore)
               ((symbol-function 'get-buffer-window)
                (lambda (&rest _) 'fake-win))
               ((symbol-function 'ghostel--window-anchored-p) (lambda (_) t)))
       (add-hook 'ghostel-inhibit-anchor-functions
                 (lambda (window force)
                   (setq veto-args (list window force))
                   t)
                 nil t)
       (meow--switch-state 'insert)
       (goto-char (point-min))
       (meow-ghostel--around-redraw (lambda (&rest _) t) 'fake)
       (should (= (point) (point-min)))
       (should (equal veto-args '(fake-win nil)))))))

(ert-deftest meow-ghostel-test-around-redraw-passes-args-and-return ()
  "The advice forwards trailing arguments (FULL, FORCE-SYNC on ghostel
0.44+) and returns the original's value; ghostel uses it to clear its
pending-redraw flags."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (meow--switch-state 'normal)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (let (received)
       (should (eq 'rendered
                   (meow-ghostel--around-redraw
                    (lambda (&rest a) (setq received a) 'rendered)
                    'fake t t)))
       (should (equal '(fake t t) received))))))

(ert-deftest meow-ghostel-test-around-redraw-passes-args-in-alt-screen ()
  "The alt-screen bypass branch also forwards trailing arguments and
returns the original's value."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (setq-local ghostel--cursor-char-pos 12)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) t)))
     (let (received)
       (should (eq 'rendered
                   (meow-ghostel--around-redraw
                    (lambda (&rest a) (setq received a) 'rendered)
                    'fake t t)))
       (should (equal '(fake t t) received))))))

;; -----------------------------------------------------------------------
;; Test: anchor-inhibit predicate
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-anchor-inhibit-predicate ()
  "The anchor veto holds only off-cursor outside insert state, sans FORCE."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-char-pos 12)
   (setq-local ghostel--cursor-pos '(11 . 0))
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
             ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
     (meow--switch-state 'normal)
     (goto-char 3)
     ;; Normal state, point off the cursor on its row: anchor the
     ;; viewport, not point.
     (should (eq 'keep-point (meow-ghostel--anchor-inhibit nil nil)))
     ;; FORCE overrides the veto.
     (should-not (meow-ghostel--anchor-inhibit nil t))
     ;; Point on the cursor: no veto.
     (goto-char 12)
     (should-not (meow-ghostel--anchor-inhibit nil nil))
     ;; Insert state: no veto.
     (meow--switch-state 'insert)
     (goto-char 3)
     (should-not (meow-ghostel--anchor-inhibit nil nil))
     ;; Mode inactive (copy mode): no veto.
     (meow--switch-state 'normal)
     (let ((ghostel--input-mode 'copy))
       (should-not (meow-ghostel--anchor-inhibit nil nil))))))

(ert-deftest meow-ghostel-test-anchor-inhibit-full-veto-above-cursor-row ()
  "Above the cursor's row the anchor veto is full; on or below it, only
point is kept."
  (meow-ghostel-test--with-status-rows
    (setq-local ghostel--cursor-pos '(0 . 1))
    (setq-local ghostel--cursor-char-pos 6)
    (goto-char 3)
    (should (eq t (meow-ghostel--anchor-inhibit nil nil)))
    (goto-char (point-max))
    (should (eq 'keep-point (meow-ghostel--anchor-inhibit nil nil)))))

(ert-deftest meow-ghostel-test-anchor-inhibit-runs-late ()
  "The anchor veto runs after functions added before the mode, so their
full veto wins."
  (meow-ghostel-test--with-meow-buffer
   (let ((other (lambda (&rest _) t)))
     (meow-ghostel-mode -1)
     (add-hook 'ghostel-inhibit-anchor-functions other nil t)
     (meow-ghostel-mode 1)
     (should (eq other (car ghostel-inhibit-anchor-functions)))
     (should (memq 'meow-ghostel--anchor-inhibit
                   (cdr ghostel-inhibit-anchor-functions))))))

;; -----------------------------------------------------------------------
;; Test: reset-cursor-point
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-reset-cursor-point ()
  "Point lands on the cursor's column on a single row."
  (meow-ghostel-test--with-meow-buffer
   (insert "hello world")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(5 . 0))
   (goto-char (point-min))
   (meow-ghostel--reset-cursor-point)
   (should (= 5 (current-column)))))

(ert-deftest meow-ghostel-test-reset-cursor-point-multiline ()
  "Point lands on the cursor's row and column across rows."
  (meow-ghostel-test--with-meow-buffer
   (insert "first\nsecond\nthird")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(3 . 2))
   (goto-char (point-min))
   (meow-ghostel--reset-cursor-point)
   (should (= 3 (line-number-at-pos)))
   (should (= 3 (current-column)))))

(ert-deftest meow-ghostel-test-reset-cursor-point-with-scrollback ()
  "The viewport-relative cursor row is offset by scrollback lines."
  (meow-ghostel-test--with-meow-buffer
   ;; 6 buffer lines, 3 viewport rows -> 3 scrollback lines.
   (insert "sb-0\nsb-1\nsb-2\nvp-0\nvp-1\nvp-2")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--term-rows 3)
   (setq-local ghostel--cursor-pos '(2 . 1)) ; viewport row 1 = "vp-1"
   (goto-char (point-min))
   (meow-ghostel--reset-cursor-point)
   (should (= 5 (line-number-at-pos)))
   (should (= 2 (current-column)))))

;; -----------------------------------------------------------------------
;; Test: goto-input-position (unit)
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-goto-input-position-sends-arrows-unit ()
  "Unit: |dx| left arrows are sent when the target is left of the cursor."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    ;; cursor col 13 (after "$ hello world"); target col 7 -> 6 LEFT.
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-goto-input-position 8))
      (should (= 6 (length keys-sent)))
      (should (cl-every (lambda (k) (equal k "left")) keys-sent)))))

(ert-deftest meow-ghostel-test-goto-input-position-ignores-hidden-cell ()
  "A cell hidden under an oversized prompt glyph does not shift the arrow count.
The renderer hides the blank cell a standalone icon claims with `(space :width 0)'."
  (meow-ghostel-test--with-input-fixture "⏵ $ " "1234"
    ;; The fixture took `ghostel--cursor-pos' before the cell was hidden,
    ;; so it still holds the terminal column, one past `current-column'.
    (let ((inhibit-read-only t))
      (put-text-property 2 3 'display '(space :width 0)))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-goto-input-position 5)) ; start of "1234"
      (should (= 4 (length keys-sent)))
      (should (cl-every (lambda (k) (equal k "left")) keys-sent)))))

(ert-deftest meow-ghostel-test-goto-input-position-crosses-hidden-cell ()
  "A hidden cell between the target and the cursor still takes an arrow.
The renderer hides the blank after an oversized glyph in typed input too."
  (meow-ghostel-test--with-input-fixture "$ " "a ⏵ bc"
    (let ((inhibit-read-only t))
      (put-text-property 6 7 'display '(space :width 0)))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-goto-input-position 3)) ; on "a"
      (should (= 6 (length keys-sent)))
      (should (cl-every (lambda (k) (equal k "left")) keys-sent)))))

(ert-deftest meow-ghostel-test-reset-cursor-point-prefers-char-pos ()
  "Point lands on the renderer's cursor position, not the terminal column.
The two differ once a cell left of the cursor is hidden."
  (meow-ghostel-test--with-input-fixture "⏵ $ " "1234"
    ;; Cursor on "3": buffer position 7, terminal column 6.
    (setq ghostel--cursor-char-pos 7
          ghostel--cursor-pos '(6 . 0))
    (let ((inhibit-read-only t))
      (put-text-property 2 3 'display '(space :width 0)))
    (goto-char (point-min))
    (meow-ghostel--reset-cursor-point)
    (should (= 7 (point)))))

(ert-deftest meow-ghostel-test-goto-input-position-no-op-at-target ()
  "No keys are sent when point already matches the terminal cursor."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-goto-input-position ghostel--cursor-char-pos))
      (should (zerop (length keys-sent))))))

;; These test the clamp contract directly by stubbing
;; `meow-ghostel--input-end' — the boundary a rightward target is trimmed
;; to.  Live coverage is the elate boundary suites.

(ert-deftest meow-ghostel-test-goto-clamps-rightward-into-suggestion ()
  "A rightward target past `meow-ghostel--input-end' (an autosuggestion)
is clamped to it: no right arrows cross the boundary (issue #493)."
  (meow-ghostel-test--with-cursor-fixture "$ " "ls" " --all"
    (let ((sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'meow-ghostel--input-end)
                 (lambda () ghostel--cursor-char-pos)))
        (meow-ghostel-goto-input-position (+ ghostel--cursor-char-pos 3)))
      (should-not (cl-find "right" sent :key #'car :test #'equal))
      (should-not (cl-find "backspace" sent :key #'car :test #'equal))
      (should (= (point) ghostel--cursor-char-pos)))))

(ert-deftest meow-ghostel-test-goto-rightward-within-input-sends-right ()
  "Rightward motion within typed input still sends right arrows — the
suggestion clamp does not over-restrict (issue #493)."
  (meow-ghostel-test--with-cursor-fixture "$ " "hel" "lo"
    (let ((sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'meow-ghostel--input-end)
                 (lambda () (+ ghostel--cursor-char-pos 2))))
        (meow-ghostel-goto-input-position (+ ghostel--cursor-char-pos 2)))
      (should (= 2 (cl-count "right" sent :key #'car :test #'equal)))
      (should-not (cl-find "backspace" sent :key #'car :test #'equal)))))

;; -----------------------------------------------------------------------
;; Test: sync-render
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-sync-render-forces-deferred-redraw ()
  "`sync-render' force-runs `ghostel--redraw-now' after a bulk-output drain.
Bulk echoes queue a timer-driven redraw, so cursor state is stale until
the timer fires; `sync-render' must close the gap before the next
command reads `ghostel--cursor-pos'."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let* ((redraw-calls 0)
           (fake-timer (run-with-timer 999 nil #'ignore))
           (ghostel--redraw-timer fake-timer)
           (ghostel--process 'fake-proc))
      (unwind-protect
          (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                    ((symbol-function 'accept-process-output)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ghostel--redraw-now)
                     (lambda (_buf) (cl-incf redraw-calls))))
            (meow-ghostel--sync-render)
            (should (= 1 redraw-calls)))
        (when (timerp fake-timer) (cancel-timer fake-timer))))))

(ert-deftest meow-ghostel-test-sync-render-no-op-when-nothing-deferred ()
  "`sync-render' does not force a redraw when the filter handled the echo."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((redraw-calls 0)
          (ghostel--redraw-timer nil)
          (ghostel--process 'fake-proc))
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _) nil))
                ((symbol-function 'ghostel--redraw-now)
                 (lambda (_buf) (cl-incf redraw-calls))))
        (meow-ghostel--sync-render)
        (should (zerop redraw-calls))))))

(ert-deftest meow-ghostel-test-sync-render-drain-loop-respects-cap ()
  "`sync-render' caps the drain loop at `*-max-iterations'."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((accept-calls 0)
          (meow-ghostel-sync-render-max-iterations 5)
          (ghostel--redraw-timer nil)
          (ghostel--process 'fake-proc))
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _) (cl-incf accept-calls) t))
                ((symbol-function 'ghostel--redraw-now) #'ignore))
        (meow-ghostel--sync-render)
        (should (= 5 accept-calls))))))

;; -----------------------------------------------------------------------
;; Test: delete / replace input region primitives
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-delete-input-region-sends-backspaces ()
  "`meow-ghostel-delete-input-region' sends one backspace per char."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-delete-input-region 3 ghostel--cursor-char-pos))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal))))))

(ert-deftest meow-ghostel-test-delete-input-region-excludes-soft-wraps ()
  "Soft-wrap newlines (renderer artifacts) don't cost a backspace."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      ;; Renderer-inserted wrap newline inside the range.
      (goto-char 6)
      (insert (propertize "\n" 'ghostel-wrap t)))
    (setq ghostel--cursor-char-pos (point-max))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        (meow-ghostel-delete-input-region 3 (point-max)))
      ;; "hel" + wrap-\n + "lo" -> 5 meaningful chars, not 6.
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal))))))

(ert-deftest meow-ghostel-test-replace-input-region-deletes-then-pastes ()
  "`meow-ghostel-replace-input-region' first deletes, then pastes."
  (meow-ghostel-test--with-input-fixture "$ " "abc"
    (let ((pasted nil)
          (keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'ghostel--paste-text)
                 (lambda (text) (setq pasted text))))
        (meow-ghostel-replace-input-region 3 ghostel--cursor-char-pos "XYZ"))
      (should (= 3 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "XYZ" pasted)))))

;; -----------------------------------------------------------------------
;; Test: input-region helpers (input-end, input-start, clamp)
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-input-end-from-input-property ()
  "`meow-ghostel--input-end' prefers the OSC 133 `ghostel-input' region."
  (meow-ghostel-test--with-cursor-fixture "$ " "hello" ""
    (cl-letf (((symbol-function 'meow-ghostel--suggestion-p)
               (lambda (&rest _) nil)))
      (should (= (point-max) (meow-ghostel--input-end))))))

(ert-deftest meow-ghostel-test-input-end-excludes-suggestion ()
  "A trailing run flagged as a suggestion moves the boundary to the cursor."
  (meow-ghostel-test--with-cursor-fixture "$ " "ls" " --all"
    (cl-letf (((symbol-function 'meow-ghostel--suggestion-p)
               (lambda (&rest _) t)))
      (should (= ghostel--cursor-char-pos (meow-ghostel--input-end))))))

(ert-deftest meow-ghostel-test-input-end-excludes-grey-suggestion ()
  "A trailing grey run after differently colored typed input is a suggestion."
  (meow-ghostel-test--with-cursor-fixture "$ " "ls" " --all"
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (put-text-property 3 5 'face '(:foreground "#e0e0e0"))
      (put-text-property 5 (point-max) 'face '(:foreground "#808080")))
    (should (= ghostel--cursor-char-pos (meow-ghostel--input-end)))
    ;; A saturated trailing color (syntax highlighting) is typed input.
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (put-text-property 5 (point-max) 'face '(:foreground "#00a0c0")))
    (should (= (point-max) (meow-ghostel--input-end)))))

(ert-deftest meow-ghostel-test-input-end-strips-padding ()
  "Without a `ghostel-input' region, trailing blanks are stripped,
but never past the live cursor."
  (meow-ghostel-test--with-input-fixture "$ " "hi   "
    ;; Cursor sits at the end of "hi   "; padding strip stops at it.
    (should (= ghostel--cursor-char-pos (meow-ghostel--input-end)))
    ;; With the cursor after the typed text, padding is stripped to "hi".
    (setq ghostel--cursor-char-pos 5)   ; after "hi"
    (setq ghostel--cursor-pos '(4 . 0))
    (should (= 5 (meow-ghostel--input-end)))))

(ert-deftest meow-ghostel-test-input-start-nil-without-prompt ()
  "`meow-ghostel--input-start' is nil when no prompt is recognized.
The clamp then leaves BEG alone instead of collapsing the range."
  (meow-ghostel-test--with-meow-buffer
   (insert "no prompt here")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-char-pos (point-max))
   (setq-local ghostel--cursor-pos (cons (current-column) 0))
   (let ((ghostel-prompt-regexp nil))
     (should-not (meow-ghostel--input-start)))))

(ert-deftest meow-ghostel-test-clamp ()
  "`meow-ghostel--clamp' raises BEG to input-start, lowers END to input-end."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    ;; Prompt is positions 1-2, input 3-7, cursor at 8.
    (let ((clamped (meow-ghostel--clamp 1 (point-max))))
      (should (= 3 (car clamped)))
      (should (= (point-max) (cdr clamped))))
    ;; END never below BEG.
    (cl-letf (((symbol-function 'meow-ghostel--input-end) (lambda () 4)))
      (let ((clamped (meow-ghostel--clamp 6 7)))
        (should (= 6 (car clamped)))
        (should (= 6 (cdr clamped)))))))

;; -----------------------------------------------------------------------
;; Test: insert / append / open commands
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-insert-drives-shell-cursor ()
  "`meow-ghostel-insert' drives the shell cursor to point and enters insert."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 4)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-insert))
      (should (= 4 target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-insert-in-prompt-lands-at-input-start ()
  "Insert / append with point inside the prompt land at the input start.
The prompt is regexp-detected; the arrows cover the typed input only, once."
  (dolist (cmd '(meow-ghostel-insert meow-ghostel-append))
    (meow-ghostel-test--with-meow-buffer
     (insert "old output\n> abc")
     (let (sent)
       (cl-letf (((symbol-function 'ghostel--send-encoded)
                  (lambda (key &rest _)
                    (push key sent)
                    ;; Stand in for the shell's echo: the cursor follows.
                    (when (equal key "left")
                      (setq ghostel--cursor-char-pos
                            (1- ghostel--cursor-char-pos))
                      (setq ghostel--cursor-pos
                            (cons (1- (car ghostel--cursor-pos)) 1)))))
                 ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                 (ghostel--cursor-pos '(5 . 1))
                 (ghostel--cursor-char-pos 17))
         (meow--switch-state 'normal)
         (goto-char 12)
         (funcall cmd)
         (should (meow-insert-mode-p))
         (should (= (point) 14))
         (should (equal sent (make-list 3 "left"))))))))

(ert-deftest meow-ghostel-test-prompt-ending-at-cursor-bounds-nothing ()
  "A prompt run that ends at the cursor is no input start.
A shell that marks its prompt but not its input (fish before 4.3) leaves
typed text marked as prompt, so the run ends at the cursor on every row;
clamping to it would block every leftward move."
  (meow-ghostel-test--with-input-fixture "> echo hello" ""
    (should (= 13 ghostel--cursor-char-pos))
    (should (= 13 (ghostel--cursor-row-input-start)))
    (should-not (meow-ghostel--input-start))
    (let (sent)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key &rest _) (push key sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-goto-input-position 8))
      (should (= 8 (point)))
      (should (equal sent (make-list 5 "left"))))))

(ert-deftest meow-ghostel-test-empty-input-prompt-matching-regexp-bounds-left ()
  "On an empty input, a prompt that the regexp also ends at the cursor
is the left limit: a leftward move from inside it sends no arrows."
  (meow-ghostel-test--with-input-fixture "> " ""
    (should (= 3 ghostel--cursor-char-pos))
    (let (sent)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key &rest _) (push key sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (let ((ghostel-prompt-regexp "^> "))
          (should (= 3 (meow-ghostel--cursor-left-limit)))
          (meow-ghostel-goto-input-position 1)
          (should (= 3 (point)))
          (should-not sent))
        (let ((ghostel-prompt-regexp nil))
          (should-not (meow-ghostel--cursor-left-limit))
          (meow-ghostel-goto-input-position 1)
          (should (equal sent '("left" "left"))))))))

(ert-deftest meow-ghostel-test-insert-in-osc133-prompt-lands-at-input-start ()
  "Insert from inside an OSC 133 prompt stops at the input start.
The arrows cover the typed input only, once."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let (sent)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key &rest _)
                   (push key sent)
                   ;; Stand in for the shell's echo: the cursor follows.
                   (when (equal key "left")
                     (setq ghostel--cursor-char-pos
                           (1- ghostel--cursor-char-pos))
                     (setcar ghostel--cursor-pos
                             (1- (car ghostel--cursor-pos))))))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (goto-char (point-min))
        (meow-ghostel-insert))
      (should (meow-insert-mode-p))
      (should (= (point) 3))
      (should (equal sent (make-list 5 "left"))))))

(ert-deftest meow-ghostel-test-goto-input-position-stops-at-input-start ()
  "A leftward target inside the prompt stops at the input start."
  (meow-ghostel-test--with-meow-buffer
   (insert "> abc")
   (let (sent)
     (cl-letf (((symbol-function 'ghostel--send-encoded)
                (lambda (key &rest _) (push key sent)))
               ((symbol-function 'meow-ghostel--sync-render) #'ignore)
               (ghostel--cursor-pos '(5 . 0))
               (ghostel--cursor-char-pos 6))
       (meow-ghostel-goto-input-position 1)
       (should (= (point) 3))
       (should (equal sent '("left" "left" "left")))))))

(ert-deftest meow-ghostel-test-goto-input-position-unclamped-without-prompt ()
  "Without a detected prompt a leftward target is not clamped."
  (meow-ghostel-test--with-meow-buffer
   (insert "abcdef")
   (let (sent)
     (cl-letf (((symbol-function 'ghostel--send-encoded)
                (lambda (key &rest _) (push key sent)))
               ((symbol-function 'meow-ghostel--sync-render) #'ignore)
               (ghostel--cursor-pos '(6 . 0))
               (ghostel--cursor-char-pos 7))
       (meow-ghostel-goto-input-position 1)
       (should (= (point) 1))
       (should (= 6 (length sent)))))))

(ert-deftest meow-ghostel-test-goto-input-position-ignores-prompt-past-cursor ()
  "A regexp prompt match ending past the cursor does not clamp the move."
  (meow-ghostel-test--with-meow-buffer
   (insert "a> bc")
   (let (sent)
     (cl-letf (((symbol-function 'ghostel--send-encoded)
                (lambda (key &rest _) (push key sent)))
               ((symbol-function 'meow-ghostel--sync-render) #'ignore)
               (ghostel--cursor-pos '(1 . 0))
               (ghostel--cursor-char-pos 2))
       ;; Clamped to the cursor; the regexp itself ends past it.
       (should (= (ghostel--cursor-row-input-start) 2))
       (meow-ghostel-goto-input-position 1)
       (should (= (point) 1))
       (should (equal sent '("left")))))))

(ert-deftest meow-ghostel-test-insert-goes-to-selection-start ()
  "With a selection, `meow-ghostel-insert' targets the region beginning."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 6)
    (push-mark 4 t t)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-insert))
      (should (= 4 target))
      (should-not (region-active-p))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-append-goes-to-selection-end ()
  "With a selection, `meow-ghostel-append' targets the region end."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 4)
    (push-mark 6 t t)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-append))
      (should (= 6 target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-append-no-selection-stays-at-point ()
  "Without a selection or the cursor-position hack, append is insert-at-point.
Meow treats point as sitting between characters."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 5)
    (let ((meow-use-cursor-position-hack nil)
          (target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-append))
      (should (= 5 target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-append-hack-advances-within-input ()
  "With `meow-use-cursor-position-hack', append advances one char."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 5)
    (let ((meow-use-cursor-position-hack t)
          (target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-append))
      (should (= 6 target)))))

(ert-deftest meow-ghostel-test-append-hack-at-cursor-does-not-advance ()
  "With the hack, append at the cursor with padding does not advance (#493).
An advance onto an RPROMPT padding cell would desync point from the
PTY cursor."
  (meow-ghostel-test--with-meow-buffer
   (insert "word")
   (insert (make-string 10 ?\s))
   (insert "rprompt")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--cursor-pos '(4 . 0))
   (setq-local ghostel--cursor-char-pos 5)
   (meow--switch-state 'normal)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
             ((symbol-function 'meow-ghostel-goto-input-position)
              (lambda (pos &rest _) (goto-char pos) t))
             ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
     (goto-char 5)                     ; point AT the cursor (end of input)
     (let ((meow-use-cursor-position-hack t))
       (meow-ghostel-append))
     (should (= 5 (point)))
     (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-open-below-goes-to-input-end-no-ret ()
  "`meow-ghostel-open-below' targets input-end and NEVER sends RET.
Vanilla `meow-open-below' sends a literal RET keyboard macro, which in
a terminal executes the current command line."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 4)
    (let ((sent '())
          (target nil))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-open-below))
      (should (equal (point-max) target))
      (should (meow-insert-mode-p))
      (should-not (cl-find "return" sent :key #'car :test #'equal))
      (should-not (cl-find "enter" sent :key #'car :test #'equal)))))

(ert-deftest meow-ghostel-test-open-above-goes-to-input-start ()
  "`meow-ghostel-open-above' targets the input start (after the prompt)."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 6)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-open-above))
      (should (= 3 target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-open-above-visual-remapped ()
  "`meow-open-above-visual' is remapped and targets the input start.
Unremapped it reaches `newline' directly, which lands in the render and
is forwarded to the shell as a stray continuation line."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (should (eq #'meow-ghostel-open-above-visual
                (command-remapping 'meow-open-above-visual)))
    (goto-char 6)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-open-above-visual))
      (should (= 3 target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-open-below-visual-remapped ()
  "`meow-open-below-visual' is remapped and targets the input end.
Unremapped its RET keyboard macro resolves through ghostel's semi-char
map to the PTY, executing the current command line."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (should (eq #'meow-ghostel-open-below-visual
                (command-remapping 'meow-open-below-visual)))
    (goto-char 4)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) (goto-char pos) t)))
        (meow-ghostel-open-below-visual))
      (should (= (meow-ghostel--input-end) target))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-open-visual-remaps-fall-through ()
  "In char mode the visual remaps defer to their vanilla commands."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (setq-local ghostel--input-mode 'char)
    (dolist (pair '((meow-ghostel-open-above-visual . meow-open-above-visual)
                    (meow-ghostel-open-below-visual . meow-open-below-visual)))
      (let ((called nil))
        (cl-letf (((symbol-function (cdr pair))
                   (lambda (&rest _) (interactive) (setq called t))))
          (funcall (car pair)))
        (should called)))))

(ert-deftest meow-ghostel-test-insert-enter-hook-syncs-column-same-row ()
  "Direct insert-state entry drives the PTY cursor to point (same row)."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 4)
    (let ((target nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (pos &rest _) (setq target pos) t)))
        (meow--switch-state 'insert))
      (should (= 4 target)))))

(ert-deftest meow-ghostel-test-insert-enter-hook-no-vertical-sync ()
  "Insert entry on a different row snaps point back to the cursor.
Driving the cursor across rows would be read as history navigation."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--term-rows 2)
   (setq-local ghostel--cursor-pos '(8 . 1))
   (setq-local ghostel--cursor-char-pos (point-max))
   (meow--switch-state 'normal)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (goto-char (point-min))           ; row 0, cursor is on row 1
     (let ((arrows '()))
       (cl-letf (((symbol-function 'ghostel--send-encoded)
                  (lambda (key mods &rest _) (push (cons key mods) arrows))))
         (meow--switch-state 'insert))
       (should-not arrows)
       (should (= (point) (point-max)))))))

(ert-deftest meow-ghostel-test-insert-enter-hook-no-op-outside-ghostel ()
  "The insert-enter hook does nothing outside ghostel buffers."
  (with-temp-buffer
    (meow-mode 1)
    (let ((moved nil))
      (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                 (lambda (&rest _) (setq moved t)))
                ((symbol-function 'meow-ghostel--reset-cursor-point)
                 (lambda () (setq moved t))))
        (meow-ghostel--insert-enter))
      (should-not moved))))

;; -----------------------------------------------------------------------
;; Test: kill / delete commands
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-kill-sends-backspaces-and-fills-kill-ring ()
  "`meow-ghostel-kill' backspaces over the selection and saves the text."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 3)                     ; start of "hello"
      (push-mark 8 t t)                 ; "hello"
      (exchange-point-and-mark)         ; point at 8, mark 3
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-kill))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring)))
      (should-not (region-active-p)))))

(ert-deftest meow-ghostel-test-kill-clamps-selection-overshoot ()
  "A selection reaching into the prompt is clamped to input-start."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char (point-min))           ; inside the prompt
      (push-mark (point-max) t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-kill))
      ;; Only "hello" (5 chars), not the "$ " prompt.
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring))))))

(ert-deftest meow-ghostel-test-kill-no-selection-falls-back-to-C-k ()
  "Without a selection, kill routes through the fallback (meow-C-k),
which dispatches through `command-remapping' to the PTY variant."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 5)                     ; "he|llo"
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-kill))
      ;; C-k analog: delete point..input-end = "llo".
      (should (= 3 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "llo" (car kill-ring))))))

(ert-deftest meow-ghostel-test-kill-append-appends ()
  "`meow-ghostel-kill-append' appends the deleted text to the last kill."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring (list "prev"))
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (setq kill-ring-yank-pointer kill-ring)
      (goto-char 3)
      (push-mark 6 t t)                 ; "hel"
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-kill-append))
      (should (= 3 (cl-count "backspace" keys-sent :test #'equal)))
      (should (string-match-p "hel" (car kill-ring)))
      (should (string-match-p "prev" (car kill-ring))))))

(ert-deftest meow-ghostel-test-kill-whole-line-clamps-to-input ()
  "`meow-ghostel-kill-whole-line' deletes the clamped input, not the prompt."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 5)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-kill-whole-line))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring))))))

(ert-deftest meow-ghostel-test-C-d-deletes-at-point ()
  "`meow-ghostel-C-d' forward-deletes at point, not at the cursor.
Sends arrows first when point is off the cursor, then a delete."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((sent '()))
      (goto-char 3)                     ; point at "h", cursor at end
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-C-d))
      (setq sent (nreverse sent))
      ;; 5 left arrows to reach point, then one forward-delete.
      (should (= 5 (cl-count "left" sent :key #'car :test #'equal)))
      (should (equal '("delete" . "") (car (last sent)))))))

(ert-deftest meow-ghostel-test-backspace-deletes-at-point ()
  "`meow-ghostel-backspace' backward-deletes at point over the PTY."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((sent '()))
      (goto-char 5)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-backspace))
      (setq sent (nreverse sent))
      (should (equal '("backspace" . "") (car (last sent)))))))

(ert-deftest meow-ghostel-test-kill-word-remapped ()
  "`meow-kill-word' is remapped so the kill reaches the PTY.
Vanilla `meow-kill-word' would kill the render instead: ghostel clears
`buffer-read-only' on a live terminal, so the `kill-region' in
`meow-kill-thing' succeeds and never reaches `meow--delete-region'."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    (should (eq #'meow-ghostel-kill-word (command-remapping 'meow-kill-word)))
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (current-prefix-arg nil)
          (keys-sent '()))
      (goto-char 3)                     ; start of "hello"
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        ;; Dispatch the way a keypress does, through the remap.
        (call-interactively (or (command-remapping 'meow-kill-word)
                                #'meow-kill-word)))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring))))))

(ert-deftest meow-ghostel-test-backward-kill-word-remapped ()
  "`meow-backward-kill-word' PTY-routes and needs its own remap.
It reaches `meow-kill-word' by plain funcall, which no remap intercepts."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    (should (eq #'meow-ghostel-backward-kill-word
                (command-remapping 'meow-backward-kill-word)))
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 8)                     ; end of "hello"
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-backward-kill-word 1))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring))))))

(ert-deftest meow-ghostel-test-kill-symbol-remapped ()
  "`meow-kill-symbol' and its backward variant are PTY-routed remaps."
  (meow-ghostel-test--with-input-fixture "$ " "foo-bar baz"
    (should (eq #'meow-ghostel-kill-symbol
                (command-remapping 'meow-kill-symbol)))
    (should (eq #'meow-ghostel-backward-kill-symbol
                (command-remapping 'meow-backward-kill-symbol)))
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 3)                     ; start of "foo-bar"
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-kill-symbol 1))
      (should (= 7 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "foo-bar" (car kill-ring))))))

(ert-deftest meow-ghostel-test-kill-word-clamps-to-input ()
  "A thing kill stops at input-end instead of running past it.
Input-end is stubbed, as in `meow-ghostel-test-clamp': the fixture's
typed run all carries `ghostel-input', so the real one returns
`point-max' and nothing would be left to clamp.  Unclamped this kill
reaches the end of \"world\" and sends 11 backspaces."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 3)
      (cl-letf (((symbol-function 'meow-ghostel--input-end) (lambda () 8))
                ((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore))
        (meow-ghostel-kill-word 2))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "hello" (car kill-ring))))))

(ert-deftest meow-ghostel-test-thing-kills-fall-through-outside-semi-char ()
  "Outside semi-char every thing-kill remap defers to its vanilla command."
  (meow-ghostel-test--with-input-fixture "$ " "hello world"
    (setq-local ghostel--input-mode 'copy)
    (dolist (pair '((meow-ghostel-kill-word . meow-kill-word)
                    (meow-ghostel-backward-kill-word . meow-backward-kill-word)
                    (meow-ghostel-kill-symbol . meow-kill-symbol)
                    (meow-ghostel-backward-kill-symbol
                     . meow-backward-kill-symbol)))
      (let ((called nil))
        (cl-letf (((symbol-function (cdr pair))
                   (lambda (&rest _) (interactive "p") (setq called t))))
          (funcall (car pair) 1))
        (should called)))))

;; -----------------------------------------------------------------------
;; Test: change commands
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-change-deletes-and-enters-insert ()
  "`meow-ghostel-change' deletes the selection and enters insert state.
Like `meow-change', the text does not land on the kill ring."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 3)
      (push-mark 8 t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
        (meow-ghostel-change))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should-not kill-ring)
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-change-no-selection-falls-back-to-change-char ()
  "Without a selection, change falls back to the change-char PTY variant."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((sent '()))
      (goto-char 3)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
        (meow-ghostel-change))
      (should (cl-find "delete" sent :key #'car :test #'equal))
      (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-change-save-kills-then-inserts ()
  "`meow-ghostel-change-save' saves the text and enters insert state."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (keys-sent '()))
      (goto-char 3)
      (push-mark 8 t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'meow-ghostel--insert-enter) #'ignore))
        (meow-ghostel-change-save))
      (should (equal "hello" (car kill-ring)))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (meow-insert-mode-p)))))

;; -----------------------------------------------------------------------
;; Test: replace commands
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-replace-pastes-kill-over-selection ()
  "`meow-ghostel-replace' deletes the selection and pastes the kill."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring (list "NEW"))
          (kill-ring-yank-pointer nil)
          (keys-sent '())
          (pasted nil))
      (setq kill-ring-yank-pointer kill-ring)
      (goto-char 3)
      (push-mark 8 t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'ghostel--paste-text)
                 (lambda (text) (setq pasted text))))
        (meow-ghostel-replace))
      (should (= 5 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "NEW" pasted)))))

(ert-deftest meow-ghostel-test-replace-char-replaces-one ()
  "`meow-ghostel-replace-char' replaces the char at point with the kill."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring (list "X"))
          (kill-ring-yank-pointer nil)
          (keys-sent '())
          (pasted nil))
      (setq kill-ring-yank-pointer kill-ring)
      (goto-char 3)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent)))
                ((symbol-function 'ghostel--paste-text)
                 (lambda (text) (setq pasted text))))
        (meow-ghostel-replace-char))
      (should (= 1 (cl-count "backspace" keys-sent :test #'equal)))
      (should (equal "X" pasted)))))

;; -----------------------------------------------------------------------
;; Test: yank / undo
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-yank-pastes-at-point-not-cursor ()
  "`meow-ghostel-yank' drives the cursor to point before pasting.
Vanilla `meow-yank' resolves C-y to `ghostel-yank', which pastes at
the terminal cursor regardless of point."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring (list "PASTE"))
          (kill-ring-yank-pointer nil)
          (sent '())
          (pasted nil))
      (setq kill-ring-yank-pointer kill-ring)
      (goto-char 3)                     ; point off the cursor
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent)))
                ((symbol-function 'meow-ghostel--sync-render) #'ignore)
                ((symbol-function 'ghostel--paste-text)
                 (lambda (text) (setq pasted text))))
        (meow-ghostel-yank))
      ;; Arrows to reach point, then bracketed paste.
      (should (= 5 (cl-count "left" sent :key #'car :test #'equal)))
      (should (equal "PASTE" pasted)))))

(ert-deftest meow-ghostel-test-yank-pop-signals-user-error ()
  "`meow-ghostel-yank-pop' signals a `user-error' in semi-char."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (should-error (meow-ghostel-yank-pop) :type 'user-error)))

(ert-deftest meow-ghostel-test-comment-signals-user-error ()
  "`meow-ghostel-comment' signals a `user-error' in semi-char.
Unremapped, `meow-comment' passes `meow--allow-modify-p' (the live
render is writable) and its M-; keyboard macro resolves through
ghostel's semi-char map to a PTY sender, typing bytes into the shell."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (should (eq #'meow-ghostel-comment (command-remapping 'meow-comment)))
    (should-error (meow-ghostel-comment) :type 'user-error)))

(ert-deftest meow-ghostel-test-comment-falls-through-outside-semi-char ()
  "Outside semi-char the comment remap defers to `meow-comment'."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (setq-local ghostel--input-mode 'copy)
    (let ((called nil))
      (cl-letf (((symbol-function 'meow-comment)
                 (lambda (&rest _) (interactive) (setq called t))))
        (meow-ghostel-comment))
      (should called))))

(ert-deftest meow-ghostel-test-undo-sends-ctrl-underscore ()
  "`meow-ghostel-undo' sends Ctrl+_ and cancels the selection."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((sent '()))
      (goto-char 3)
      (push-mark 6 t t)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent))))
        (meow-ghostel-undo))
      (should (equal '(("_" . "ctrl")) sent))
      (should-not (region-active-p)))))

;; -----------------------------------------------------------------------
;; Test: kbd-macro overrides (motions must not hit the PTY)
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-meow-next-moves-point-without-pty ()
  "`meow-next' moves point via the kbd override; zero PTY traffic.
Without the override C-n resolves to a PTY sender = shell history."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two\nline-three")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--term-rows 3)
   (setq-local ghostel--cursor-pos '(0 . 2))
   (setq-local ghostel--cursor-char-pos (1- (point-max)))
   (meow--switch-state 'normal)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (goto-char (point-min))
     (let ((sent '()))
       (cl-letf (((symbol-function 'ghostel--send-encoded)
                  (lambda (key mods &rest _) (push (cons key mods) sent))))
         (meow-next nil))
       (should-not sent)
       (should (= 2 (line-number-at-pos)))))))

(ert-deftest meow-ghostel-test-meow-next-clamps-at-cursor-row ()
  "`meow-next' cannot move below the terminal cursor's row."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two\nline-three")
   (setq-local ghostel--term 'fake)
   (setq-local ghostel--term-rows 3)
   (setq-local ghostel--cursor-pos '(0 . 1)) ; cursor on line-two
   (setq-local ghostel--cursor-char-pos 10)
   (meow--switch-state 'normal)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (goto-char (point-min))
     (meow-next nil)
     (should (= 2 (line-number-at-pos)))
     (meow-next nil)                    ; would land on line-three
     (should (= 2 (line-number-at-pos))))))

(ert-deftest meow-ghostel-test-meow-next-keeps-goal-column ()
  "Successive `meow-next' calls keep the goal column across a short line."
  (meow-ghostel-test--with-meow-buffer
   (insert "long-line-xxxxxxx\nab\nlong-line-yyyyyyy\n> ")
   (setq-local ghostel--term-rows 4)
   (setq-local ghostel--cursor-pos '(2 . 3))
   (setq-local ghostel--cursor-char-pos (point-max))
   (meow--switch-state 'normal)
   (goto-char (point-min))
   (move-to-column 12)
   (let ((this-command nil)
         (last-command nil))
     (meow-next nil)
     (should (= 2 (current-column)))
     (setq last-command this-command)
     (meow-next nil))
   (should (= 3 (line-number-at-pos)))
   (should (= 12 (current-column)))))

(ert-deftest meow-ghostel-test-next-line-stops-at-buffer-end ()
  "Moving past the last line stops there without signaling."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two")
   (setq-local ghostel--term-rows 2)
   (setq-local ghostel--cursor-pos '(8 . 1))
   (setq-local ghostel--cursor-char-pos (point-max))
   (goto-char (point-min))
   (meow-ghostel-next-line 5)
   (should (= 2 (line-number-at-pos)))
   (meow-ghostel-next-line 1)
   (should (= 2 (line-number-at-pos)))))

(ert-deftest meow-ghostel-test-next-line-count-defaults-to-one ()
  "Called from Lisp without COUNT, the command moves one line."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two\nline-three")
   (setq-local ghostel--term-rows 3)
   (setq-local ghostel--cursor-pos '(10 . 2))
   (setq-local ghostel--cursor-char-pos (point-max))
   (goto-char (point-min))
   (meow-ghostel-next-line)
   (should (= 2 (line-number-at-pos)))
   (setq-local ghostel--input-mode 'emacs)
   (meow-ghostel-next-line)
   (should (= 3 (line-number-at-pos)))))

(ert-deftest meow-ghostel-test-next-line-inactive-is-vanilla ()
  "Outside semi-char the command moves like `next-line': below the cursor
row, and signaling `end-of-buffer' on the last line."
  (meow-ghostel-test--with-meow-buffer
   (insert "line-one\nline-two\nline-three")
   (setq-local ghostel--term-rows 3)
   (setq-local ghostel--cursor-pos '(0 . 0))
   (setq-local ghostel--cursor-char-pos (point-min))
   (setq-local ghostel--input-mode 'emacs)
   (goto-char (point-min))
   (meow-ghostel-next-line 2)
   (should (= 3 (line-number-at-pos)))
   (should-error (meow-ghostel-next-line 1) :type 'end-of-buffer)))

(ert-deftest meow-ghostel-test-meow-left-right-move-point-without-pty ()
  "`meow-left' / `meow-right' are pure point motion; zero PTY traffic."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char 5)
    (let ((sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent))))
        (meow-left)
        (should (= 4 (point)))
        (meow-right)
        (should (= 5 (point))))
      (should-not sent))))

(ert-deftest meow-ghostel-test-back-to-indentation-goes-to-input-start ()
  "`meow-back-to-indentation' lands after the prompt, not at buffer BOL."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (goto-char (point-max))
    (let ((sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent))))
        (meow-back-to-indentation))
      (should-not sent)
      (should (= 3 (point))))))

(ert-deftest meow-ghostel-test-meow-save-copies-without-pty ()
  "`meow-save' copies the selection; the M-w kbd macro must not reach
the PTY (ghostel's semi-char map binds M-w to a sender)."
  (meow-ghostel-test--with-input-fixture "$ " "hello"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (sent '()))
      (goto-char 3)
      (push-mark 8 t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key mods &rest _) (push (cons key mods) sent))))
        (meow-save))
      (should-not sent)
      (should (equal "hello" (car kill-ring))))))

;; -----------------------------------------------------------------------
;; Test: line mode
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-line-mode-active-p ()
  "`meow-ghostel--line-mode-active-p' is true with markers in line mode."
  (meow-ghostel-test--with-line-mode "$ echo hello" 3 13
    (should (meow-ghostel--line-mode-active-p))
    (should-not (meow-ghostel--active-p))))

(ert-deftest meow-ghostel-test-line-mode-active-p-needs-markers ()
  "Predicate returns nil in line mode if the input markers are unset."
  (meow-ghostel-test--with-meow-buffer
   (setq-local ghostel--input-mode 'line)
   (setq-local ghostel--line-input-start nil)
   (setq-local ghostel--line-input-end nil)
   (should-not (meow-ghostel--line-mode-active-p))))

(ert-deftest meow-ghostel-test-insert-enter-skips-sync-in-line-mode ()
  "The insert-enter hook does not touch cursor sync in line mode."
  (meow-ghostel-test--with-line-mode "$ echo hi" 3 10
    (cl-letf ((ghostel--cursor-pos '(0 . 0)))
      (meow--switch-state 'normal)
      (let ((sync-called nil))
        (cl-letf (((symbol-function 'meow-ghostel-goto-input-position)
                   (lambda (&rest _) (setq sync-called t)))
                  ((symbol-function 'meow-ghostel--reset-cursor-point)
                   (lambda () (setq sync-called t))))
          (meow--switch-state 'insert))
        (should-not sync-called)))))

(ert-deftest meow-ghostel-test-open-above-jumps-to-line-input-start ()
  "Open-above in line mode lands at `ghostel--line-input-start'."
  (meow-ghostel-test--with-line-mode "$ echo hello" 3 13
    (meow--switch-state 'normal)
    (goto-char (point-max))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-open-above))
      (should (= (point) 3))
      (should (meow-insert-mode-p))
      (should-not keys-sent))))

(ert-deftest meow-ghostel-test-open-below-jumps-to-line-input-end ()
  "Open-below in line mode lands at `ghostel--line-input-end'."
  (meow-ghostel-test--with-line-mode "$ echo hello" 3 13
    (meow--switch-state 'normal)
    (goto-char (point-min))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _) (push key keys-sent))))
        (meow-ghostel-open-below))
      (should (= (point) 13))
      (should (meow-insert-mode-p))
      (should-not keys-sent))))

(ert-deftest meow-ghostel-test-kill-edits-buffer-in-line-mode ()
  "Kill in line mode falls through to vanilla meow and edits the text.
The kbd override resolves `meow--kbd-kill-region' to `kill-region',
so line mode's own keymap cannot misroute it."
  (meow-ghostel-test--with-line-mode "hello world" 1 12
    (meow--switch-state 'normal)
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (bs-count 0))
      (goto-char (point-min))
      (push-mark 6 t t)
      (exchange-point-and-mark)
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (when (equal key "backspace") (cl-incf bs-count)))))
        (meow-ghostel-kill))
      (should (= bs-count 0))
      (should (equal " world" (buffer-string)))
      (should (equal "hello" (car kill-ring))))))

(defmacro meow-ghostel-test--with-protected-line-mode (text start end &rest body)
  "Line mode over TEXT with input START..END and the text around it read-only.
Runs BODY in normal state with an empty kill ring."
  (declare (indent 3) (debug t))
  `(meow-ghostel-test--with-line-mode ,text ,start ,end
     (ghostel--line-mode-apply-readonly ,start ,end)
     (meow--switch-state 'normal)
     (let ((kill-ring nil)
           (kill-ring-yank-pointer nil))
       ,@body)))

(defun meow-ghostel-test--select (selection)
  "Activate SELECTION with point at its end.
The optional arguments of `meow--select' differ between meow releases."
  (meow--select selection)
  (activate-mark))

(defun meow-ghostel-test--select-line ()
  "Select the current line as `meow-line' does."
  (meow-ghostel-test--select
   (meow--make-selection '(expand . line)
                         (line-beginning-position)
                         (line-end-position))))

(ert-deftest meow-ghostel-test-line-mode-kill-line-selection-clears-input ()
  "A line selection over the prompt row kills only the input; the prompt
and the read-only rows after the input stay."
  (meow-ghostel-test--with-protected-line-mode "$ echo hello\nstatus" 3 13
    (goto-char 5)
    (meow-ghostel-test--select-line)
    (meow-ghostel-kill)
    (should (equal "$ \nstatus" (buffer-string)))
    (should (equal "echo hello" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-kill-last-input-line ()
  "Killing the last line of a multi-line input leaves an empty line, as
on a buffer's last line, without touching the text after the input."
  (meow-ghostel-test--with-protected-line-mode "$ ab\ncd\nstatus" 3 8
    (goto-char 7)
    (meow-ghostel-test--select-line)
    (meow-ghostel-kill)
    (should (equal "$ ab\n\nstatus" (buffer-string)))
    (should (equal "cd" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-kill-plain-region ()
  "A region without a meow selection type, such as a mouse drag, is
clamped to the input too."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (goto-char (point-max))
    (push-mark 1 t t)
    (should-not (meow--selection-type))
    (meow-ghostel-kill)
    (should (equal "$  suggest" (buffer-string)))
    (should (equal "echo hi" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-kill-append-line-selection ()
  "Kill-append of a line selection keeps meow's newline separator."
  (meow-ghostel-test--with-protected-line-mode "$ echo hello\nstatus" 3 13
    (kill-new "prev")
    (goto-char 5)
    (meow-ghostel-test--select-line)
    (meow-ghostel-kill-append)
    (should (equal "$ \nstatus" (buffer-string)))
    (should (equal "prev\necho hello" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-kill-without-selection ()
  "Kill without a selection in line mode runs the C-k fallback within
the input."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (goto-char 8)
    (meow-ghostel-kill)
    (should (equal "$ echo  suggest" (buffer-string)))
    (should (equal "hi" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-change-without-selection-at-end ()
  "Change without a selection at the input end acts as at the end of a
buffer: the read-only text after the input is not deleted."
  (meow-ghostel-test--with-protected-line-mode "$ hi suggest" 3 5
    (goto-char 5)
    (meow-ghostel-change)
    (should (equal "$ hi suggest" (buffer-string)))
    (should (= 5 (point)))))

(ert-deftest meow-ghostel-test-line-mode-kill-inner-input-line ()
  "Killing an inner line of a multi-line input takes its own newline."
  (meow-ghostel-test--with-protected-line-mode "$ ab\ncd\nstatus" 3 8
    (goto-char 4)
    (meow-ghostel-test--select-line)
    (meow-ghostel-kill)
    (should (equal "cd\nstatus" (substring (buffer-string) 2)))))

(ert-deftest meow-ghostel-test-line-mode-kill-after-input-is-noop ()
  "A selection the clamp empties kills nothing and leaves the kill ring."
  (meow-ghostel-test--with-protected-line-mode "$ hi suggest" 3 5
    (goto-char 5)
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) 5 (point-max)))
    (meow-ghostel-kill)
    (should (equal "$ hi suggest" (buffer-string)))
    (should-not kill-ring)
    (should-not (region-active-p))))

(ert-deftest meow-ghostel-test-line-mode-kill-append-clamps ()
  "Kill-append in line mode appends only the input part of the selection."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (kill-new "x")
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) 8 (point-max)))
    (meow-ghostel-kill-append)
    (should (equal "$ echo  suggest" (buffer-string)))
    (should (equal "xhi" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-change-clamps ()
  "Change in line mode deletes only the input part, then enters insert."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) (point-max) 8))
    (meow-ghostel-change)
    (should (equal "$ echo  suggest" (buffer-string)))
    (should (= 8 (point)))
    (should (meow-insert-mode-p))))

(ert-deftest meow-ghostel-test-line-mode-change-emptied-enters-insert ()
  "A change the clamp empties enters insert state at the input end."
  (meow-ghostel-test--with-protected-line-mode "$ hi suggest" 3 5
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) 5 (point-max)))
    (meow-ghostel-change)
    (should (equal "$ hi suggest" (buffer-string)))
    (should (= 5 (point)))
    (should (meow-insert-mode-p))))

(ert-deftest meow-ghostel-test-line-mode-change-save-clamps ()
  "Change-save in line mode kills only the input part, then enters insert."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) 8 (point-max)))
    (meow-ghostel-change-save)
    (should (equal "$ echo  suggest" (buffer-string)))
    (should (equal "hi" (car kill-ring)))
    (should (meow-insert-mode-p))))

(ert-deftest meow-ghostel-test-line-mode-replace-clamps ()
  "Replace in line mode replaces only the input part of the selection."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (kill-new "X")
    (meow-ghostel-test--select
     (meow--make-selection '(expand . char) 1 10))
    (meow-ghostel-replace)
    (should (equal "$ X suggest" (buffer-string)))))

(ert-deftest meow-ghostel-test-line-mode-kill-whole-line ()
  "Kill-whole-line in line mode kills the input line, not the prompt."
  (meow-ghostel-test--with-protected-line-mode "$ echo hello\nstatus" 3 13
    (goto-char 5)
    (meow-ghostel-kill-whole-line)
    (should (equal "$ \nstatus" (buffer-string)))
    (should (equal "echo hello" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-kill-word-stops-at-input-end ()
  "A thing kill in line mode stops at the end of the input."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi suggest" 3 10
    (goto-char 8)
    (meow-ghostel-kill-word 2)
    (should (equal "$ echo  suggest" (buffer-string)))
    (should (equal "hi" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-backward-kill-word-stops-at-input-start ()
  "A backward thing kill in line mode stops at the start of the input."
  (meow-ghostel-test--with-protected-line-mode "$ echo hi" 3 10
    (goto-char 5)
    (meow-ghostel-backward-kill-word 3)
    (should (equal "$ ho hi" (buffer-string)))
    (should (equal "ec" (car kill-ring)))))

(ert-deftest meow-ghostel-test-line-mode-repeated-backward-kill-prepends ()
  "Consecutive backward thing kills in line mode build the kill in order."
  (meow-ghostel-test--with-protected-line-mode "$ ls foo-bar" 3 13
    (goto-char 13)
    (meow-ghostel-backward-kill-word 1)
    (setq last-command 'kill-region)
    (meow-ghostel-backward-kill-word 1)
    (should (equal "$ ls " (buffer-string)))
    (should (equal "foo-bar" (car kill-ring)))))

;; -----------------------------------------------------------------------
;; Test: fall-through outside ghostel / when inactive
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-kill-no-op-outside-ghostel ()
  "The PTY variants call vanilla meow outside ghostel buffers."
  (with-temp-buffer
    (meow-mode 1)
    (meow--switch-state 'normal)
    (insert "hello world")
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil))
      (goto-char (point-min))
      (push-mark 6 t t)
      (exchange-point-and-mark)
      (meow-ghostel-kill)
      (should (equal " world" (buffer-string))))))

(ert-deftest meow-ghostel-test-active-p-guards ()
  "`meow-ghostel--active-p' requires semi-char, a live process, no alt-screen."
  (meow-ghostel-test--with-meow-buffer
   (setq-local ghostel--term 'fake)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (should (meow-ghostel--active-p))
     (let ((ghostel--input-mode 'copy))
       (should-not (meow-ghostel--active-p)))
     (let ((ghostel--input-mode 'char))
       (should-not (meow-ghostel--active-p)))
     ;; No process, or an exited one: inactive, keys must not be
     ;; encoded to the closed channel (evil-ghostel's #555).
     (let ((ghostel--process nil))
       (should-not (meow-ghostel--active-p)))
     (let ((dead (meow-ghostel-test--live-process)))
       (delete-process dead)
       (let ((ghostel--process dead))
         (should-not (meow-ghostel--active-p)))))
   ;; Alt-screen: inactive even in semi-char.
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) t)))
     (should-not (meow-ghostel--active-p)))
   ;; No terminal handle: inactive.
   (setq-local ghostel--term nil)
   (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil)))
     (should-not (meow-ghostel--active-p)))))

;; -----------------------------------------------------------------------
;; Test: cursor style override
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-cursor-style-override ()
  "Outside alt-screen meow owns the cursor; in alt-screen the terminal does."
  (meow-ghostel-test--with-meow-buffer
   (setq-local ghostel--term 'fake)
   (let ((blink-stopped nil)
         (meow-updated nil)
         (orig-called nil))
     (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) nil))
               ((symbol-function 'ghostel--cursor-blink-stop)
                (lambda () (setq blink-stopped t)))
               ((symbol-function 'meow--update-cursor)
                (lambda () (setq meow-updated t))))
       (meow-ghostel--override-cursor-style
        (lambda () (setq orig-called t)))
       (should blink-stopped)
       (should meow-updated)
       (should-not orig-called))
     ;; Alt-screen: defer to the terminal's style.
     (setq blink-stopped nil meow-updated nil orig-called nil)
     (cl-letf (((symbol-function 'ghostel--alt-screen-p) (lambda (&rest _) t)))
       (meow-ghostel--override-cursor-style
        (lambda () (setq orig-called t)))
       (should orig-called)
       (should-not blink-stopped)))))

;; -----------------------------------------------------------------------
;; Test: ESC routing
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-escape-init-from-defcustom ()
  "Activating the mode initializes `meow-ghostel--escape-mode'."
  (let ((meow-ghostel-escape 'terminal))
    (meow-ghostel-test--with-meow-buffer
     (should (eq 'terminal meow-ghostel--escape-mode)))))

(ert-deftest meow-ghostel-test-escape-mode-terminal-sends-pty ()
  "In `terminal' mode ESC goes to the PTY; insert state stays."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-test--with-escape-stubs nil
     (setq meow-ghostel--escape-mode 'terminal)
     (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
       (meow--switch-state 'insert))
     (meow-ghostel-escape)
     (should (equal '(("escape" . "")) sent))
     (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-escape-terminal-runs-user-input-hook ()
  "Terminal-bound ESC runs `ghostel--on-user-input' housekeeping."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-test--with-escape-stubs nil
     (setq meow-ghostel--escape-mode 'terminal)
     (let ((user-input-called nil))
       (cl-letf (((symbol-function 'ghostel--on-user-input)
                  (lambda (&rest _) (setq user-input-called t))))
         (meow-ghostel-escape))
       (should user-input-called)))))

(ert-deftest meow-ghostel-test-escape-mode-meow-exits-insert ()
  "In `meow' mode ESC runs `meow-insert-exit' -> normal state."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-test--with-escape-stubs nil
     (setq meow-ghostel--escape-mode 'meow)
     (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
       (meow--switch-state 'insert))
     (meow-ghostel-escape)
     (should-not sent)
     (should (meow-normal-mode-p)))))

(ert-deftest meow-ghostel-test-escape-auto-altscreen-sends-pty ()
  "In `auto' mode with alt-screen active, ESC goes to the PTY."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-test--with-escape-stubs t
     (setq meow-ghostel--escape-mode 'auto)
     (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
       (meow--switch-state 'insert))
     (meow-ghostel-escape)
     (should (equal '(("escape" . "")) sent))
     (should (meow-insert-mode-p)))))

(ert-deftest meow-ghostel-test-escape-auto-no-altscreen-exits-insert ()
  "In `auto' mode without alt-screen, ESC exits insert state."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-test--with-escape-stubs nil
     (setq meow-ghostel--escape-mode 'auto)
     (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
       (meow--switch-state 'insert))
     (meow-ghostel-escape)
     (should-not sent)
     (should (meow-normal-mode-p)))))

(ert-deftest meow-ghostel-test-escape-toggle-cycle ()
  "`meow-ghostel-toggle-send-escape' cycles auto -> terminal -> meow."
  (meow-ghostel-test--with-meow-buffer
   (setq meow-ghostel--escape-mode 'auto)
   (meow-ghostel-toggle-send-escape)
   (should (eq 'terminal meow-ghostel--escape-mode))
   (meow-ghostel-toggle-send-escape)
   (should (eq 'meow meow-ghostel--escape-mode))
   (meow-ghostel-toggle-send-escape)
   (should (eq 'auto meow-ghostel--escape-mode))))

(ert-deftest meow-ghostel-test-escape-toggle-prefix-set ()
  "Numeric prefixes 1/2/3 set auto/terminal/meow directly."
  (meow-ghostel-test--with-meow-buffer
   (meow-ghostel-toggle-send-escape 2)
   (should (eq 'terminal meow-ghostel--escape-mode))
   (meow-ghostel-toggle-send-escape 3)
   (should (eq 'meow meow-ghostel--escape-mode))
   (meow-ghostel-toggle-send-escape 1)
   (should (eq 'auto meow-ghostel--escape-mode))))

(ert-deftest meow-ghostel-test-escape-toggle-prefix-invalid ()
  "An out-of-range prefix signals a `user-error'."
  (meow-ghostel-test--with-meow-buffer
   (should-error (meow-ghostel-toggle-send-escape 4) :type 'user-error)
   (should-error (meow-ghostel-toggle-send-escape 0) :type 'user-error)
   (should-error (meow-ghostel-toggle-send-escape -1) :type 'user-error)))

(ert-deftest meow-ghostel-test-escape-mode-buffer-local ()
  "The ESC routing mode is buffer-local."
  (let ((a (generate-new-buffer " *meow-ghostel-test-esc-a*"))
        (b (generate-new-buffer " *meow-ghostel-test-esc-b*")))
    (unwind-protect
        (progn
          (dolist (buf (list a b))
            (with-current-buffer buf
              (ghostel-mode)
              (setq-local ghostel--term-rows 100)
              (meow-mode 1)
              (meow-ghostel-mode 1)))
          (with-current-buffer a
            (meow-ghostel-toggle-send-escape 2)
            (should (eq 'terminal meow-ghostel--escape-mode)))
          (with-current-buffer b
            (should (eq meow-ghostel-escape meow-ghostel--escape-mode))))
      (when (buffer-live-p a) (kill-buffer a))
      (when (buffer-live-p b) (kill-buffer b)))))

;; -----------------------------------------------------------------------
;; Test: selecting the typed text on leaving insert state
;; -----------------------------------------------------------------------

(defun meow-ghostel-test--type (text)
  "Insert TEXT at the end of the buffer as echoed input; move point after it."
  (goto-char (point-max))
  (meow-ghostel-test--insert text)
  (setq ghostel--cursor-char-pos (point)))

(defmacro meow-ghostel-test--with-insert-options (options &rest body)
  "Run BODY with only the `meow-select-on-*' OPTIONS enabled.
PTY keys are discarded."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'ghostel--send-encoded) #'ignore)
             ((symbol-function 'meow-ghostel--sync-render) #'ignore))
     (cl-progv '(meow-select-on-insert meow-select-on-append
                 meow-select-on-open meow-select-on-change)
         (mapcar (lambda (o) (and (memq o ,options) t))
                 '(insert append open change))
       ,@body)))

(defun meow-ghostel-test--check-insert-exit-selection (command option setup)
  "Check that leaving insert state after COMMAND selects as OPTION says.
SETUP is called first.  OPTION is a `meow-select-on-*' suffix; with it off,
all the others are on."
  (let ((all '(insert append open change)))
    (dolist (on (if (and (eq option 'open) (not (boundp 'meow-select-on-open)))
                    '(nil)
                  '(nil t)))
      (ert-info ((format "%s, %s %s" command option on))
        (funcall setup
                 (lambda ()
                   (meow-ghostel-test--with-insert-options
                       (if on (list option) (remq option all))
                     (funcall command)
                     (let ((start (point)))
                       (meow-ghostel-test--type "new")
                       (meow-ghostel-escape)
                       (should (meow-normal-mode-p))
                       (if (not on)
                           (should-not (region-active-p))
                         (should (region-active-p))
                         (should (= start (region-beginning)))
                         (should (= (point) (region-end))))))))))))

(ert-deftest meow-ghostel-test-insert-exit-selects-only-as-configured ()
  "Leaving insert state selects the typed text only when the option of the
command that entered it is on, whatever the other options are."
  (dolist (case '((meow-ghostel-insert insert)
                  (meow-ghostel-append append)
                  (meow-ghostel-open-below open)
                  (meow-ghostel-open-above open)
                  (meow-ghostel-change-char change)
                  (meow-ghostel-change change)
                  (meow-ghostel-change-save change)))
    (meow-ghostel-test--check-insert-exit-selection
     (car case) (cadr case)
     (lambda (check)
       (meow-ghostel-test--with-input-fixture "$ " "ab"
         (when (memq (car case) '(meow-ghostel-change meow-ghostel-change-save))
           (push-mark 3 t t))
         (funcall check))))))

(ert-deftest meow-ghostel-test-line-mode-insert-exit-selects-as-configured ()
  "In line mode the open commands, and changes the clamp empties, select
the typed text on leaving insert state as their options say."
  (dolist (case '((meow-ghostel-open-below open)
                  (meow-ghostel-open-above open)
                  (meow-ghostel-change change)
                  (meow-ghostel-change-save change)))
    (meow-ghostel-test--check-insert-exit-selection
     (car case) (cadr case)
     (lambda (check)
       (meow-ghostel-test--with-line-mode "$ hi" 3 5
         (meow--switch-state 'normal)
         (if (eq (cadr case) 'open)
             (funcall check)
           ;; A selection right after the input, which the clamp empties.
           (meow-ghostel-test--insert " suggest")
           (set-marker ghostel--line-input-end 5)
           (meow-ghostel-test--select
            (meow--make-selection '(expand . char) 5 (point-max)))
           (cl-letf (((symbol-function 'meow-ghostel-test--type)
                      (lambda (text) (meow-ghostel-test--insert text))))
             (funcall check))))))))

(ert-deftest meow-ghostel-test-insert-exit-after-submit-selects-nothing ()
  "A command run since entering insert state leaves nothing to select,
however insert state is left."
  (dolist (exit '(meow-ghostel-escape
                  meow-insert-exit
                  (lambda () (meow--switch-state 'keypad))))
    (meow-ghostel-test--with-input-fixture "$ " ""
      (meow-ghostel-test--with-insert-options '(change)
        (meow-ghostel-change-char)
        (meow-ghostel-test--type "ls\nfile\n$ ")
        (funcall exit)
        (should-not (meow-insert-mode-p))
        (should-not (region-active-p))
        (should (= (point) (point-max)))))))

(ert-deftest meow-ghostel-test-insert-exit-stale-position-below-point ()
  "An insert position left below the input by a cleared screen is dropped."
  (dolist (pos '(8 100))
    (meow-ghostel-test--with-input-fixture "$ " ""
      (meow-ghostel-test--with-insert-options '(change)
        (meow-ghostel-change-char)
        (save-excursion (meow-ghostel-test--insert "\n\n\n\n\n\n"))
        (setq-local meow--insert-pos pos)
        (meow-ghostel-escape)
        (should-not (region-active-p))))))

(ert-deftest meow-ghostel-test-insert-exit-selects-across-soft-wrap ()
  "Typed text that wrapped onto further rows is selected whole."
  (meow-ghostel-test--with-input-fixture "$ " ""
    (meow-ghostel-test--with-insert-options '(change)
      (meow-ghostel-change-char)
      (meow-ghostel-test--type
       (concat "aaa" (propertize "\n" 'ghostel-wrap t)
               "bbb" (propertize "\n" 'ghostel-wrap t) "cc"))
      (meow-ghostel-escape)
      (should (region-active-p))
      (should (= 3 (region-beginning)))
      (should (= (point-max) (region-end))))))

(ert-deftest meow-ghostel-test-line-mode-insert-exit-selects-within-input ()
  "In line mode the typed text is selected when it lies within the input.
The input may hold newlines; text before its start was submitted."
  (dolist (case '((3 t) (11 nil)))
    (meow-ghostel-test--with-line-mode "$ one\ntwo\n$ x" 3 14
      (set-marker ghostel--line-input-start (car case))
      (meow-ghostel-test--with-insert-options '(change)
        (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
          (meow--switch-state 'insert))
        (setq-local meow--insert-pos 4
                    meow--insert-activate-mark t)
        (goto-char (point-max))
        (meow-ghostel-escape)
        (should (eq (cadr case) (region-active-p)))))))

;; -----------------------------------------------------------------------
;; Test: native module end-to-end
;; -----------------------------------------------------------------------

(ert-deftest meow-ghostel-test-goto-input-position-end-to-end ()
  "End-to-end: `meow-ghostel-goto-input-position' sends LEFT arrows
against a real libghostty terminal."
  (meow-ghostel-test--with-buffer 5 40 "$ echo hello world"
    (should (equal '(18 . 0) ghostel--cursor-pos))
    (let ((keys-sent '()))
      (cl-letf (((symbol-function 'ghostel--send-encoded)
                 (lambda (key _mods &rest _)
                   (push key keys-sent))))
        ;; Target: position 8 = column 7 (start of "hello").
        (meow-ghostel-goto-input-position 8))
      (should (= 11 (length keys-sent)))
      (should (cl-every (lambda (k) (equal k "left")) keys-sent)))))

(ert-deftest meow-ghostel-test-goto-input-position-with-scrollback ()
  "Regression: goto-input-position subtracts scrollback from buffer lines."
  (skip-unless (fboundp 'ghostel--new))
  (with-temp-buffer
    (ghostel-mode)
    (let ((term (ghostel--new 5 40 1000)))
      (setq-local ghostel--term term)
      (setq-local ghostel--term-rows 5)
      (dotimes (i 12)
        (ghostel--write-vt term (format "row-%02d\r\n" i)))
      (ghostel--write-vt term "tail")
      (meow-mode 1)
      (meow-ghostel-mode 1)
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t))
        (ghostel--redraw term t))
      (let* ((tpos ghostel--cursor-pos)
             (trow (cdr tpos))
             (target-viewport-row (1- trow))
             (scrollback (max 0 (- (count-lines (point-min) (point-max))
                                   ghostel--term-rows)))
             (target-pos (save-excursion
                           (goto-char (point-min))
                           (forward-line (+ scrollback target-viewport-row))
                           (move-to-column (car tpos))
                           (point))))
        (let ((keys-sent '()))
          (cl-letf (((symbol-function 'ghostel--send-encoded)
                     (lambda (key _mods &rest _)
                       (push key keys-sent))))
            (meow-ghostel-goto-input-position target-pos))
          (should (= 1 (length keys-sent)))
          (should (equal "up" (car keys-sent))))))))

(ert-deftest meow-ghostel-test-redraw-preserves-point-normal-native ()
  "Native: redraws preserve point in meow normal state."
  (meow-ghostel-test--with-buffer 5 40 "first\r\nsecond\r\nthird"
    (meow--switch-state 'normal)
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (goto-char (point-min))
      (move-to-column 3)
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t))
        (ghostel--redraw term t))
      (should (= 3 (current-column)))
      (should (= 1 (line-number-at-pos))))))

(ert-deftest meow-ghostel-test-redraw-moves-point-insert-native ()
  "Native: redraws snap point to the terminal cursor in insert state."
  (meow-ghostel-test--with-buffer 5 40 "hello world"
    (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
      (meow--switch-state 'insert))
    (goto-char (point-min))
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (ghostel--redraw term t))
    (should (= 11 (current-column)))))

(ert-deftest meow-ghostel-test-redraw-force-sync-native ()
  "Native: the advice accepts the FORCE-SYNC argument (ghostel 0.44+)
and passes the module's completed-rendering result through."
  (meow-ghostel-test--with-buffer 5 40 "hello world"
    (meow--switch-state 'normal)
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (should (ghostel--redraw term t t)))))

(defmacro meow-ghostel-test--with-repainted-selection (state &rest body)
  "Select \"echo\" on the row \"$ echo hello\" in meow STATE, repaint
the row through a full redraw cycle, then run BODY."
  (declare (indent 1) (debug t))
  `(meow-ghostel-test--with-buffer 6 40 "$ echo hello"
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (ghostel--redraw-now (current-buffer) t)
       (cl-letf (((symbol-function 'meow-ghostel--insert-enter) #'ignore))
         (meow--switch-state ,state))
       (goto-char 7)
       (push-mark 3 t t)
       (should (region-active-p))
       (ghostel--write-vt term "\r$ ECHO hello")
       (ghostel--redraw-now (current-buffer) t)
       (should (equal "$ ECHO hello"
                      (buffer-substring-no-properties
                       (point-min) (line-end-position 1))))
       ,@body)))

(ert-deftest meow-ghostel-test-selection-survives-repaint-normal-native ()
  "Native: a selection on a repainted row stays active in normal state."
  (meow-ghostel-test--with-repainted-selection 'normal
    (should (region-active-p))
    (should (= 3 (region-beginning)))
    (should (= 7 (region-end)))))

(ert-deftest meow-ghostel-test-selection-dropped-on-repaint-insert-native ()
  "Native: in insert state ghostel deactivates a repainted selection."
  (meow-ghostel-test--with-repainted-selection 'insert
    (should-not (region-active-p))))

;; -----------------------------------------------------------------------
;; Runner
;; -----------------------------------------------------------------------

(defun meow-ghostel-test-run ()
  "Run all meow-ghostel tests in batch mode."
  (ert-run-tests-batch-and-exit "^meow-ghostel-test-"))

(provide 'meow-ghostel-test)
;;; meow-ghostel-test.el ends here
