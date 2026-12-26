;;; meow-ghostel.el --- Meow integration for ghostel -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Daniel Kraus <daniel@kraus.my>

;; Author: Daniel Kraus <daniel@kraus.my>
;; URL: https://github.com/dakra/meow-ghostel
;; Version: 0.1.0
;; Keywords: convenience terminals
;; Package-Requires: ((emacs "28.1") (meow "1.5.0") (ghostel "0.64.0"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Meow integration for the ghostel terminal emulator.
;;
;; The ghostel buffer is a read-only render of the terminal grid, so
;; meow's editing commands cannot modify it directly.  Instead, the
;; selection-based editing commands (kill, change, replace, yank, …)
;; clamp their range to [input-start, input-end] and apply it over the
;; PTY: arrow keys, backspaces, and bracketed paste drive the shell's
;; own line editor (readline / zle / fish).  Selection motions stay
;; vanilla meow — point and region move freely over the rendered rows.
;;
;; In INSERT state keystrokes fall through meow's (nearly empty) insert
;; keymap to ghostel's semi-char map and reach the PTY unmodified, so no
;; passthrough layer is needed.
;;
;; Outside semi-char input mode (`line' / `copy' / `emacs' / `char'
;; modes, or an alt-screen TUI) every command falls through to `meow-*'.
;; In line mode the kills, changes, and replacements are first limited to
;; the input, as the text around it is read-only.  Entering insert state
;; leaves copy or Emacs mode; entering one of them from insert state
;; switches to normal state.
;;
;; Meow ships no default keybindings, so all commands are installed via
;; `[remap meow-*]' bindings and buffer-local `meow--kbd-*' overrides;
;; they route through whatever layout your `meow-setup' defines.  Bind
;; `ghostel-previous-prompt' / `ghostel-next-prompt' yourself if you
;; want prompt navigation.
;;
;; BEACON state is unsupported in ghostel buffers: its commands edit the
;; buffer directly, but the terminal render owns that text, so the edits
;; reach the shell at the terminal cursor rather than at each beacon.
;;
;; Enable by adding to your init:
;;
;;   (use-package meow-ghostel
;;     :after (ghostel meow)
;;     :hook (ghostel-mode . meow-ghostel-mode))

;;; Code:

(require 'subr-x)
(require 'thingatpt)
(require 'meow)
(require 'ghostel)

(defvar meow-ghostel-mode)
(defvar meow--insert-activate-mark)     ; not in meow 1.5.0


;; Customization

(defgroup meow-ghostel nil
  "Meow integration for ghostel."
  :group 'ghostel
  :prefix "meow-ghostel-")

(defcustom meow-ghostel-initial-state 'insert
  "Initial meow state for new `ghostel-mode' buffers.
Setting via Customize, `setopt', or `customize-set-variable' applies the
change immediately through `meow-mode-state-list'.  This option owns the
`ghostel-mode' entry in that list."
  :type '(choice (const :tag "Insert" insert)
                 (const :tag "Normal" normal)
                 (const :tag "Motion" motion)
                 (symbol :tag "Other state"))
  :set (lambda (sym val)
         (set-default-toplevel-value sym val)
         (setf (alist-get 'ghostel-mode meow-mode-state-list) val)))

(defcustom meow-ghostel-escape 'auto
  "Where insert-state ESC is routed in ghostel buffers.

`auto'     - to the terminal in alt-screen mode (vim, less, htop, …);
             otherwise meow's binding switches to normal state.
`terminal' - always send ESC to the terminal.
`meow'     - always run meow's binding.

Sets the initial value of the buffer-local routing mode; change it per
buffer with \\[meow-ghostel-toggle-send-escape]."
  :type '(choice (const :tag "Auto (alt-screen heuristic)" auto)
                 (const :tag "Always to terminal" terminal)
                 (const :tag "Always to meow" meow)))

(defcustom meow-ghostel-sync-render-max-iterations 10
  "Iteration cap for waiting on terminal output to settle.
Each iteration waits up to 50 ms, bounding the total wait at ~500 ms."
  :type 'integer)

;; Apply at load: a plain `setq' before load skips the `:set' above.
(setf (alist-get 'ghostel-mode meow-mode-state-list)
      meow-ghostel-initial-state)

(defvar meow-ghostel-syntax-table (make-syntax-table ghostel-mode-syntax-table)
  "Syntax table installed by `meow-ghostel-mode'.
`meow-ghostel-word-boundaries' is realized into it on install.")

(defcustom meow-ghostel-word-boundaries "!\"#$%&'()*+,-./:;<=>?@[\\]^`{|}~"
  "Characters that end words but join symbols in ghostel buffers.

The default matches Vim's iskeyword: letters, digits, and underscore are
word constituents, so `w', `b', `e', and `meow-mark-word' stop at path
components (`bar' in `~/src/foo/bar.txt').  The boundaries get symbol
syntax, so the symbol commands (\"W\", \"B\", \"E\", `meow-mark-symbol',
the \"e\" thing) span the whole path.

The table drives every syntax-based word command, not only meow's: while
`meow-ghostel-mode' is on, double-click and line-mode `M-f' likewise see
path components (`mouse-1-double-click-prefer-symbols', Emacs 30.1 and
later, makes double-click select the whole path again).  Link clicking
and `ghostel-find-file-at-point' are unaffected.

nil keeps ghostel's path-aware `ghostel-mode-syntax-table'.  While a
string is installed it takes precedence for printable ASCII, so
`ghostel-word-boundary-string' only governs non-ASCII characters.

The option is global (buffer-local values are ignored).  `setopt' or
`customize-set-variable' applies a change to live buffers at once; a
plain `setq' applies at the next mode enable."
  :type '(choice (const :tag "Keep ghostel's path-aware boundaries" nil)
                 (string :tag "Boundary characters"))
  :initialize #'custom-initialize-default
  :set (lambda (sym newval)
         (set-default-toplevel-value sym newval)
         (dolist (buf (buffer-list))
           (when (buffer-local-value 'meow-ghostel-mode buf)
             (with-current-buffer buf
               (meow-ghostel--restore-word-boundaries)
               (meow-ghostel--install-word-boundaries))))))


;; Guard predicates

(defun meow-ghostel--active-p ()
  "Return non-nil when meow-ghostel PTY routing should intercept.
True in `semi-char' input mode with a live process and outside alt-screen —
the only state in which `meow-ghostel-*' commands send PTY keys rather than
running `meow-*'.  Once the shell exits, keys must not be encoded to the
closed channel, so every command falls back to vanilla meow."
  (and meow-ghostel-mode
       ghostel--term
       ghostel--process (process-live-p ghostel--process)
       (eq ghostel--input-mode 'semi-char)
       (not (ghostel-alt-screen-p))))

(defun meow-ghostel--line-mode-active-p ()
  "Return non-nil when line mode editing is in effect.
Then shell input is plain buffer text between `ghostel--line-input-start'
and `ghostel--line-input-end', so meow's commands apply directly."
  (and meow-ghostel-mode
       (eq ghostel--input-mode 'line)
       (markerp ghostel--line-input-start)
       (markerp ghostel--line-input-end)))


;; Cursor synchronization

(defun meow-ghostel--scrollback-lines ()
  "Return the count of scrollback lines above the viewport."
  (max 0 (- (count-lines (point-min) (point-max)) ghostel--term-rows)))

(defun meow-ghostel--reset-cursor-point ()
  "Move Emacs point to the terminal cursor."
  (cond
   ((ghostel-cursor-point) (goto-char (ghostel-cursor-point)))
   ((and ghostel--term ghostel--term-rows ghostel--cursor-pos)
    (goto-char (point-min))
    (forward-line (+ (meow-ghostel--scrollback-lines) (cdr ghostel--cursor-pos)))
    (move-to-column (car ghostel--cursor-pos)))))

(defun meow-ghostel--point-viewport-row ()
  "Return the viewport row of point, 0-indexed, or nil.
Comparable to `ghostel--cursor-pos''s row."
  (when ghostel--term-rows
    (- (line-number-at-pos (point) t) 1 (meow-ghostel--scrollback-lines))))

;; Redraw: preserve meow point/selection semantics.  Point follows the
;; cursor in insert state (where typed chars land there).  In normal and
;; motion state without a selection it follows exactly while parked at the
;; cursor, and keeps its column and its row offset from the cursor while
;; elsewhere on or below the cursor's row; above that row it stays put.
;; An active selection is restored around the repaint, and outside insert
;; state it stays active even when the repaint rewrote its rows.

(defun meow-ghostel--following-window-p ()
  "Return non-nil when the buffer's window follows the live output.
No window showing the buffer counts as following."
  (let ((win (get-buffer-window (current-buffer) t)))
    (or (null win) (ghostel--window-anchored-p win))))

(defun meow-ghostel--cursor-bol ()
  "Return the start of the terminal cursor's line, or nil."
  (when-let* ((cursor (ghostel-cursor-point)))
    (save-excursion
      (goto-char cursor)
      (line-beginning-position))))

(defun meow-ghostel--around-redraw (orig-fn term &rest args)
  "Apply meow point/selection handling around `ghostel--redraw'.
ORIG-FN is the advised function, called with TERM and ARGS (FULL and
FORCE-SYNC); its value is returned so callers can see whether rendering
completed, and point moves only when it did.  Skipped in alt-screen."
  (if (and meow-ghostel-mode
           (not (ghostel-alt-screen-p)))
      (let* ((region-p (region-active-p))
             (saved-mark (and region-p (mark t)))
             ;; Sampled pre-render (window check included): only then does
             ;; point on or below the cursor's row mean the user has not
             ;; left the prompt; the render advances the cursor and a burst
             ;; un-anchors the window.
             (cursor-bol (meow-ghostel--cursor-bol))
             (riding (and (not region-p)
                          (or (meow-normal-mode-p) (meow-motion-mode-p))
                          (eq ghostel--input-mode 'semi-char)
                          cursor-bol
                          (>= (point) cursor-bol)
                          (meow-ghostel--following-window-p)))
             (tracked (and riding (= (point) (ghostel-cursor-point))))
             (saved-rows (and riding (not tracked)
                              (count-lines cursor-bol (line-beginning-position))))
             (saved-col (and saved-rows (current-column)))
             result)
        ;; The repaint's buffer edits set `deactivate-mark'; without
        ;; binding it, streaming output would drop an active selection
        ;; at the end of the current command.
        (let ((deactivate-mark nil))
          (setq result (apply orig-fn term args)))
        (when result
          (cond
           (tracked
            (when-let* ((cursor (ghostel-cursor-point)))
              (goto-char cursor)))
           (saved-col
            (when-let* ((cursor (ghostel-cursor-point)))
              (goto-char cursor)
              (forward-line saved-rows)
              ;; The buffer ends in an empty line below the last row.
              (when (and (eobp) (bolp))
                (forward-line -1))
              (move-to-column saved-col)))
           ;; Don't drag point to the cursor while the user reads
           ;; scrollback; redisplay would yank the viewport back to the
           ;; bottom each frame.  A `ghostel-inhibit-anchor-functions'
           ;; veto (e.g. a compile buffer with `compilation-scroll-output'
           ;; nil) blocks the drag the same way it blocks the window anchor.
           ((and (meow-insert-mode-p)
                 (meow-ghostel--following-window-p)
                 (not (run-hook-with-args-until-success
                       'ghostel-inhibit-anchor-functions
                       (get-buffer-window (current-buffer) t) nil)))
            (meow-ghostel--reset-cursor-point))))
        (when saved-mark
          (set-marker (mark-marker) (min saved-mark (point-max))))
        result)
    (apply orig-fn term args)))

(defun meow-ghostel--anchor-inhibit (_window force)
  "Keep ghostel's redraw anchor off a point roaming off the live cursor.
A `ghostel-inhibit-anchor-functions' entry for the states outside insert
with point off the cursor: returns t above the cursor's row and
`keep-point' on or below it.  Returns nil when FORCE."
  (and (not force)
       (meow-ghostel--active-p)
       (not (meow-insert-mode-p))
       (ghostel-cursor-point)
       (/= (point) (ghostel-cursor-point))
       (if (< (point) (meow-ghostel--cursor-bol)) t 'keep-point)))

(defun meow-ghostel--deactivate-repainted-region-p (&rest _)
  "Return non-nil where ghostel may deactivate a repainted selection.
`:before-while' advice on `ghostel--deactivate-repainted-region'.
Outside insert state on the main screen the selection is the operand
of the next meow command and stays active: without it a kill deletes
to the end of the input instead."
  (or (not meow-ghostel-mode)
      (not meow-mode)
      (meow-insert-mode-p)
      (ghostel-alt-screen-p)))

;; Cursor style: let meow control cursor shape

(defun meow-ghostel--override-cursor-style (orig-fn)
  "Let meow control cursor shape instead of the terminal.
ORIG-FN is the advised setter (STYLE, VISIBLE); deferred to in alt-screen."
  (if (and meow-ghostel-mode
           ghostel--term
           (not (ghostel-alt-screen-p)))
      ;; Meow owns the cursor now; end any terminal-driven blink that a
      ;; full-screen app left running before we exited the alt-screen.
      (progn (ghostel--cursor-blink-stop)
             (meow--update-cursor))
    (funcall orig-fn)))


;; Meow state hooks

(defun meow-ghostel--exit-readonly ()
  "Leave copy or Emacs mode for the terminal; return non-nil if it did.
The exit moves point to the live cursor.  A column on the cursor's row
is kept, but not inside a detected prompt."
  (when (memq ghostel--input-mode '(copy emacs))
    (let ((col (and (ghostel-point-on-cursor-row-p) (current-column))))
      (ghostel-readonly-exit)
      (meow-ghostel--reset-cursor-point)
      (when col
        (move-to-column col)
        (when-let* ((start (meow-ghostel--cursor-left-limit)))
          (goto-char (max (point) start)))))
    t))

(defun meow-ghostel--insert-enter ()
  "Drive the terminal cursor to point on insert entry (safety net).
On a different row, snap point back to the cursor instead — up/down arrows
would be read as shell history navigation.
Insert entry first leaves copy or Emacs mode."
  (when (derived-mode-p 'ghostel-mode)
    (meow-ghostel--exit-readonly)
    (when (meow-ghostel--active-p)
      (let ((trow (cdr ghostel--cursor-pos))
            (erow (or (meow-ghostel--point-viewport-row) 0)))
        (if (equal erow trow)
            (meow-ghostel-goto-input-position (point))
          (meow-ghostel--reset-cursor-point))))))

(defun meow-ghostel--insert-pos-stale-p ()
  "Return non-nil when `meow--insert-pos' is outside the current input.
Outside line mode the input ends at a line break that is not a soft wrap."
  (if (meow-ghostel--line-mode-active-p)
      (not (<= ghostel--line-input-start
               meow--insert-pos
               ghostel--line-input-end))
    (let ((end (max (point) meow--insert-pos))
          (stale nil))
      (save-excursion
        (goto-char (min (point) meow--insert-pos))
        (while (and (not stale) (search-forward "\n" end t))
          (setq stale (not (get-text-property (1- (point)) 'ghostel-wrap)))))
      stale)))

(defun meow-ghostel--cancel-stale-selection ()
  "Cancel meow's selection of typed text when it leaves the current input.
On `meow-insert-exit-hook'; otherwise the selection would span the output
of the commands run since `meow--insert-pos'."
  (when (and meow--insert-pos (meow-ghostel--insert-pos-stale-p))
    (meow--cancel-selection)))

(defun meow-ghostel--readonly-enter ()
  "Leave insert state so motion keys browse the read-only buffer.
On `ghostel-readonly-enter-hook'.  Insert state binds no printable keys,
so they would reach ghostel's fast-exit map, leave the read-only mode,
and type into the terminal."
  (when (meow-insert-mode-p)
    ;; Leaving insert state selects from `meow--insert-pos' to point,
    ;; which would move the mark of the mouse selection or search
    ;; landing that brought the buffer here.
    (setq-local meow--insert-pos nil)
    (meow--switch-state 'normal)))

(defconst meow-ghostel--switch-hooks
  '(meow-normal-mode-hook meow-motion-mode-hook)
  "Hooks running `meow-ghostel--sync-readonly-switches'.
A state's mode hook runs on entering and on leaving it, which covers
every switch into and out of the two browsing states.")

(defun meow-ghostel--sync-readonly-switches ()
  "Keep prompt jumps and search landings in semi-char in normal/motion state.
These states browse the buffer themselves, and the PTY-routed commands
act only in semi-char.  Other states keep ghostel's switches."
  (if (or (meow-normal-mode-p) (meow-motion-mode-p))
      (setq-local ghostel-prompt-navigation-input-mode nil
                  ghostel-point-leave-input-mode nil)
    (kill-local-variable 'ghostel-prompt-navigation-input-mode)
    (kill-local-variable 'ghostel-point-leave-input-mode)))


;; Input region: boundaries on the cursor row.  ghostel core provides the
;; prompt boundary (`ghostel-input-start-point'); we add the right edge.

(defun meow-ghostel--suggestion-p (cursor region-end)
  "Non-nil when [CURSOR, REGION-END) looks like an autosuggestion.
That is a single greyed-out color run to the region end, past typed input;
see `ghostel--suggestion-p'."
  (and (meow-ghostel--input-start)            ; typed input precedes the cursor
       (< cursor region-end)                  ; a trailing run exists
       (ghostel--suggestion-p cursor region-end (1- cursor))))

(defun meow-ghostel--input-end ()
  "Return the position just after typed input on the cursor row, or nil.
Prefers the first `ghostel-input' region (OSC 133), else end-of-line minus
padding; a trailing autosuggestion is excluded (boundary at the cursor)."
  (when-let* ((cursor (ghostel-cursor-point)))
    (save-excursion
      (goto-char cursor)
      (let* ((bol (line-beginning-position))
             (eol (line-end-position))
             (region-start (text-property-any bol eol 'ghostel-input t))
             (region-end (and region-start
                              (next-single-property-change
                               region-start 'ghostel-input nil eol))))
        (cond
         ((and region-end (< cursor region-end)
               (meow-ghostel--suggestion-p cursor region-end))
          cursor)
         (region-end)
         ;; No `ghostel-input' region: strip renderer padding back from
         ;; EOL, but never past the live cursor — on an empty prompt that
         ;; would strip the prompt's trailing space and land the operator
         ;; clamp inside the prompt.
         (t (goto-char eol)
            (skip-chars-backward " \t" bol)
            (max (point) cursor)))))))

(defun meow-ghostel--input-start ()
  "Return the prompt boundary on the cursor row, or nil if undetected.
Unlike `ghostel-input-start-point', returns nil (not the cursor) when no
prompt is recognized, so a command's BEG stays unclamped rather than
collapsing the range — vterm's behaviour for shells without prompt tracking.
A prompt that ends at the cursor counts as unrecognized too: a shell that
marks its prompt but not its input (fish before 4.3) leaves typed text
marked as prompt, so there the prompt ends at the cursor on every row."
  (let ((s (ghostel-input-start-point))
        (cursor (ghostel-cursor-point)))
    (and s cursor (< s cursor) s)))

(defun meow-ghostel--cursor-left-limit ()
  "Return the input start the terminal cursor cannot move left of, or nil.
A prompt ending at the cursor counts only when `ghostel-prompt-regexp' ends
there too: a shell that sends OSC 133 A without B marks typed text as prompt."
  (when-let* ((cursor (ghostel-cursor-point))
              (start (ghostel-input-start-point))
              ((or (< start cursor)
                   (eql cursor (ghostel--regex-prompt-end cursor)))))
    start))

(defun meow-ghostel--clamp (beg end)
  "Clamp BEG..END to the editable input region; return a (BEG . END) cons.
BEG is raised to `meow-ghostel--input-start', END lowered to
`meow-ghostel--input-end', so selection overshoot (a word selection on the
last word) can't over-delete past the live input.  END is never below BEG."
  (let* ((start (meow-ghostel--input-start))
         (input-end (meow-ghostel--input-end))
         (beg (or beg (point)))
         (end (or end beg))
         (b (if start (max beg start) beg))
         (e (if input-end (min end input-end) end)))
    (cons b (max b e))))

(defun meow-ghostel--line-mode-clamp (beg end)
  "Clamp BEG..END to the line-mode input; return a (BEG . END) cons.
A range that does not touch the input is returned as is.  Line mode
makes the text before and after the input read-only."
  (let ((start (marker-position ghostel--line-input-start))
        (input-end (marker-position ghostel--line-input-end)))
    (if (or (> beg input-end) (< end start))
        (cons beg end)
      (let ((b (min (max beg start) input-end)))
        (cons b (max b (min end input-end)))))))

(defun meow-ghostel--line-mode-call (command)
  "Call COMMAND with its selection limited to the line-mode input.
The selection is clamped to the input and COMMAND runs narrowed to it,
so neither the selection nor the newline a line kill takes reaches the
read-only text around the input.  A selection the clamp empties is
cancelled with point where it was clamped to, and COMMAND does not run;
return nil then, else non-nil.  Without a selection, COMMAND's
`meow-selection-command-fallback' runs narrowed."
  (if (not (region-active-p))
      (progn
        (ghostel--line-mode-in-input
         (lambda () (meow-ghostel--selection-fallback command)))
        t)
    (let* ((beg (region-beginning))
           (end (region-end))
           (clamped (meow-ghostel--line-mode-clamp beg end))
           (b (car clamped))
           (e (cdr clamped)))
      (if (and (= b e) (< beg end))
          (progn (meow--cancel-selection)
                 (goto-char b)
                 nil)
        (let ((backward (meow--direction-backward-p)))
          (set-marker (mark-marker) (if backward e b))
          (goto-char (if backward b e)))
        (ghostel--line-mode-in-input (lambda () (call-interactively command)))
        t))))

;; PTY-driven input editing.  Drive the shell's line editor (readline/zle/fish)
;; with arrow keys, backspaces, and bracketed paste over the PTY.
;; Only meaningful in semi-char input mode.

(defun meow-ghostel--sync-render ()
  "Drain pending PTY output so cursor state reflects the latest echo.
Loops `accept-process-output' (capped by
`meow-ghostel-sync-render-max-iterations'), then flushes any deferred redraw.
No liveness check: it would race process death, and draining a dead
process is already a no-op."
  (when ghostel--process
    (let ((iter 0))
      (while (and (< iter meow-ghostel-sync-render-max-iterations)
                  (accept-process-output ghostel--process 0.05 nil t))
        (setq iter (1+ iter))))
    (when ghostel--redraw-timer
      (ghostel--redraw-now (current-buffer)))))

(defun meow-ghostel--cell-column (pos)
  "Return the column of POS, counting every terminal cell on its row.
The renderer hides the blank cell a standalone oversized glyph claims
with a zero-width space display spec.  `current-column' skips that cell,
but the shell's line editor still steps over it."
  (save-excursion
    (goto-char pos)
    (let ((col (current-column))
          (p (line-beginning-position)))
      (while (< p pos)
        (when (equal (get-text-property p 'display) '(space :width 0))
          (setq col (1+ col)))
        (setq p (1+ p)))
      col)))

(defun meow-ghostel-goto-input-position (pos)
  "Drive the terminal cursor and Emacs point to buffer position POS.
On the cursor row a rightward target is clamped to `meow-ghostel--input-end',
so the move never right-arrows across a trailing autosuggestion, which the
shell would accept (zsh-autosuggestions / fish).  A leftward one is clamped
to `meow-ghostel--cursor-left-limit'.  Only meaningful in semi-char
mode.  Returns non-nil when it ran.
Both ends of the horizontal move are measured with
`meow-ghostel--cell-column'."
  (when (and ghostel--term ghostel--cursor-pos)
    (let* ((cursor (ghostel-cursor-point))
           (start-col (if cursor
                          (meow-ghostel--cell-column cursor)
                        (car ghostel--cursor-pos)))
           (start-row-vp (cdr ghostel--cursor-pos))
           (target-row-vp (or (ghostel--viewport-row-at pos) start-row-vp))
           (dy (- target-row-vp start-row-vp)))
      (when (and (zerop dy) cursor)
        (if (> pos cursor)
            ;; At end-of-input a right arrow accepts the greyed suggestion.
            ;; `input-end' excludes it, so stopping there never accepts.
            (setq pos (min pos (or (meow-ghostel--input-end) pos)))
          ;; The shell cannot move left into the prompt.
          (when-let* ((start (meow-ghostel--cursor-left-limit)))
            (setq pos (max pos start)))))
      (let ((dx (- (meow-ghostel--cell-column pos) start-col)))
        (cond ((> dy 0) (dotimes (_ dy) (ghostel--send-encoded "down" "")))
              ((< dy 0) (dotimes (_ (abs dy)) (ghostel--send-encoded "up" ""))))
        (cond ((> dx 0) (dotimes (_ dx) (ghostel--send-encoded "right" "")))
              ((< dx 0) (dotimes (_ (abs dx)) (ghostel--send-encoded "left" ""))))
        (when (or (/= dx 0) (/= dy 0))
          (meow-ghostel--sync-render))
        (goto-char pos)
        t))))

(defun meow-ghostel-delete-input-region (beg end)
  "Delete BEG..END from input by backspacing over the PTY; return the count.
Soft-wrap newlines are skipped (renderer artifacts).  Leaves point at BEG;
the delete lands when the shell echoes it.  Semi-char only."
  (let ((count (length (ghostel--filter-soft-wraps (buffer-substring beg end)))))
    (when (> count 0)
      (meow-ghostel-goto-input-position end)
      (dotimes (_ count)
        (ghostel--send-encoded "backspace" ""))
      ;; Keep cursor state current for commands that continue editing.
      (meow-ghostel--sync-render)
      (goto-char beg))
    count))

(defun meow-ghostel-replace-input-region (beg end string)
  "Replace the BEG..END range with STRING via the terminal PTY.
Deletes the range with `meow-ghostel-delete-input-region', then pastes
STRING through bracketed paste.  Only meaningful in `semi-char' mode."
  (let ((deleted (meow-ghostel-delete-input-region beg end)))
    (when (and (> deleted 0) string (not (string-empty-p string)))
      (ghostel--paste-text string))
    deleted))


;; Selection fallback: meow looks up `this-command' in
;; `meow-selection-command-fallback', but under a remap `this-command' is
;; the meow-ghostel variant, missing the alist.  Look up the original
;; command instead, and route the fallback back through `command-remapping'
;; so it hits our PTY variants too.

(defun meow-ghostel--selection-fallback (command)
  "Run COMMAND's `meow-selection-command-fallback' entry, or signal.
The fallback is dispatched through `command-remapping'."
  (if-let* ((fallback (alist-get command meow-selection-command-fallback)))
      (call-interactively (or (command-remapping fallback) fallback))
    (error "No selection")))


;; Motions (kbd-macro override targets; the rest stay vanilla meow)

(defun meow-ghostel-next-line (&optional count)
  "Move COUNT lines down, but not past the terminal cursor's row.
COUNT defaults to 1.
Installed as the buffer-local `meow--kbd-forward-line' target."
  (interactive "p")
  (setq count (or count 1))
  ;; Count as `next-line', so the next vertical motion keeps the goal column.
  (setq this-command 'next-line)
  (if (not (meow-ghostel--active-p))
      (line-move count)
    (let ((cursor-line (and ghostel--cursor-pos
                            (save-excursion
                              (meow-ghostel--reset-cursor-point)
                              (1- (line-number-at-pos (point) t)))))
          (col (current-column)))
      (line-move count t)
      (when (and cursor-line
                 (> (1- (line-number-at-pos (point) t)) cursor-line))
        (goto-char (point-min))
        (forward-line cursor-line)
        (move-to-column col)))))

(defun meow-ghostel-back-to-indentation ()
  "Move to the first input character after the prompt.
Installed as the buffer-local `meow--kbd-back-to-indentation' target."
  (interactive)
  (if (or (meow-ghostel--active-p)
          (meow-ghostel--line-mode-active-p))
      (ghostel-beginning-of-input-or-line)
    (back-to-indentation)))


;; Insert / Append / Open

(defun meow-ghostel--switch-to-insert (select)
  "Switch to insert state.
Non-nil SELECT makes leaving it select the text typed from point, as
meow's `meow-select-on-*' options ask for."
  (meow--switch-state 'insert)
  (when select
    (setq-local meow--insert-pos (point)
                meow--insert-activate-mark t)))

(defun meow-ghostel-insert ()
  "Enter insert state at the selection start, driving the shell cursor."
  (interactive)
  (if (or (not (meow-ghostel--active-p)) meow--temp-normal)
      (call-interactively #'meow-insert)
    (meow--direction-backward)
    (meow--cancel-selection)
    (if (ghostel-point-on-cursor-row-p)
        (let* ((input-end (meow-ghostel--input-end))
               (target (if input-end (min (point) input-end) (point))))
          (meow-ghostel-goto-input-position target))
      (when-let* ((target (ghostel-input-start-point)))
        (meow-ghostel-goto-input-position target)))
    (meow-ghostel--switch-to-insert meow-select-on-insert)))

(defun meow-ghostel-append ()
  "Enter insert state at the selection end, driving the shell cursor."
  (interactive)
  (if (or (not (meow-ghostel--active-p)) meow--temp-normal)
      (call-interactively #'meow-append)
    (if (region-active-p)
        (progn
          (meow--direction-forward)
          (meow--cancel-selection)
          (let ((input-end (meow-ghostel--input-end)))
            (meow-ghostel-goto-input-position
             (if input-end (min (point) input-end) (point)))))
      (cond
       ((not (ghostel-point-on-cursor-row-p))
        (when-let* ((target (ghostel-input-start-point)))
          (meow-ghostel-goto-input-position target)))
       ;; No selection: honor `meow-use-cursor-position-hack' (advance one
       ;; cell like vim's `a'), but never onto RPROMPT padding and never
       ;; past input-end, where a right arrow accepts a suggestion.
       ((and meow-use-cursor-position-hack (not (eobp)))
        (let* ((cur (ghostel-cursor-point))
               (target
                (if (and cur (>= (point) cur)
                         (save-excursion
                           (goto-char cur)
                           (or (eolp) (looking-at-p "[ \t]"))))
                    (point)
                  (let ((input-end (meow-ghostel--input-end)))
                    (min (1+ (point)) (or input-end (1+ (point))))))))
          (meow-ghostel-goto-input-position target)))
       (t
        (let ((input-end (meow-ghostel--input-end)))
          (meow-ghostel-goto-input-position
           (if input-end (min (point) input-end) (point)))))))
    (meow-ghostel--switch-to-insert meow-select-on-append)))

(defun meow-ghostel--open-below (fallback)
  "Enter insert state at the end of input; elsewhere run FALLBACK.
Never runs the vanilla command in semi-char: its RET keyboard macro
resolves through ghostel's map to the PTY, executing the command line.
Copy and Emacs mode are left first; their RET binding sends it too."
  (unless meow--temp-normal
    (meow-ghostel--exit-readonly))
  (cond
   ((and (meow-ghostel--active-p) (not meow--temp-normal))
    (meow--cancel-selection)
    (when-let* ((target (meow-ghostel--input-end)))
      (meow-ghostel-goto-input-position target))
    (meow-ghostel--switch-to-insert (bound-and-true-p meow-select-on-open)))
   ((meow-ghostel--line-mode-active-p)
    (goto-char (marker-position ghostel--line-input-end))
    (meow-ghostel--switch-to-insert (bound-and-true-p meow-select-on-open)))
   (t (call-interactively fallback))))

(defun meow-ghostel-open-below ()
  "Enter insert state at the end of input."
  (interactive)
  (meow-ghostel--open-below #'meow-open-below))

(defun meow-ghostel-open-below-visual ()
  "Enter insert state at the end of input.
The visual variant needs its own entry: it reaches the RET keyboard
macro directly rather than through `meow-open-below'."
  (interactive)
  (meow-ghostel--open-below #'meow-open-below-visual))

(defun meow-ghostel--open-above (fallback)
  "Enter insert state at the start of input; elsewhere run FALLBACK.
Never runs the vanilla command in semi-char: its `newline' lands in the
render, which ghostel forwards to the shell as a stray continuation line.
Copy and Emacs mode are left first."
  (unless meow--temp-normal
    (meow-ghostel--exit-readonly))
  (cond
   ((and (meow-ghostel--active-p) (not meow--temp-normal))
    (meow--cancel-selection)
    (when-let* ((target (ghostel-input-start-point)))
      (meow-ghostel-goto-input-position target))
    (meow-ghostel--switch-to-insert (bound-and-true-p meow-select-on-open)))
   ((meow-ghostel--line-mode-active-p)
    (goto-char (marker-position ghostel--line-input-start))
    (meow-ghostel--switch-to-insert (bound-and-true-p meow-select-on-open)))
   (t (call-interactively fallback))))

(defun meow-ghostel-open-above ()
  "Enter insert state at the start of input."
  (interactive)
  (meow-ghostel--open-above #'meow-open-above))

(defun meow-ghostel-open-above-visual ()
  "Enter insert state at the start of input.
The visual variant needs its own entry: it reaches `newline' directly
rather than through `meow-open-above'."
  (interactive)
  (meow-ghostel--open-above #'meow-open-above-visual))


;; Kill / Delete

(defun meow-ghostel-kill ()
  "Kill the selection through the terminal when editing live input.
The range is clamped to the current input; the killed text still lands
on the kill ring.  Join-type selections are treated as plain regions."
  (interactive)
  (cond
   ((meow-ghostel--line-mode-active-p)
    (meow-ghostel--line-mode-call #'meow-kill))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-kill))
   (t
    (if (not (region-active-p))
        (meow-ghostel--selection-fallback 'meow-kill)
      (let* ((clamped (meow-ghostel--clamp (region-beginning) (region-end)))
             (beg (car clamped))
             (end (cdr clamped))
             (text (ghostel--filter-soft-wraps
                    (filter-buffer-substring beg end))))
        (meow--cancel-selection)
        (unless (string-empty-p text)
          (let ((select-enable-clipboard meow-use-clipboard))
            (kill-new text)))
        (meow-ghostel-delete-input-region beg end))))))

(defun meow-ghostel-kill-append ()
  "Kill the selection through the terminal, appending to the latest kill."
  (interactive)
  (cond
   ((meow-ghostel--line-mode-active-p)
    (meow-ghostel--line-mode-call #'meow-kill-append))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-kill-append))
   (t
    (if (not (region-active-p))
        (meow-ghostel--selection-fallback 'meow-kill-append)
      (let* ((clamped (meow-ghostel--clamp (region-beginning) (region-end)))
             (beg (car clamped))
             (end (cdr clamped))
             (text (ghostel--filter-soft-wraps
                    (filter-buffer-substring beg end))))
        (meow--cancel-selection)
        (unless (string-empty-p text)
          (let ((select-enable-clipboard meow-use-clipboard))
            (kill-append (meow--prepare-string-for-kill-append text) nil)))
        (meow-ghostel-delete-input-region beg end))))))

(defun meow-ghostel-kill-whole-line ()
  "Kill the whole input line through the terminal.
In line mode, from inside the input, kill the line within the input."
  (interactive)
  (cond
   ((and (meow-ghostel--line-mode-active-p)
         (<= ghostel--line-input-start (point) ghostel--line-input-end))
    (let* ((start (marker-position ghostel--line-input-start))
           (input-end (marker-position ghostel--line-input-end))
           (beg (max (line-beginning-position) start))
           (end (min (1+ (line-end-position)) input-end)))
      ;; Like on a buffer's last line, take the newline before it.
      (when (and (= end input-end) (> beg start) (eq (char-before beg) ?\n))
        (setq beg (1- beg)))
      (when (< beg end)
        (let ((select-enable-clipboard meow-use-clipboard))
          (kill-region beg end)))))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-kill-whole-line))
   (t
    (let* ((clamped (meow-ghostel--clamp (line-beginning-position)
                                         (line-end-position)))
           (beg (car clamped))
           (end (cdr clamped))
           (text (ghostel--filter-soft-wraps
                  (filter-buffer-substring beg end))))
      (unless (string-empty-p text)
        (let ((select-enable-clipboard meow-use-clipboard))
          (kill-new text)))
      (meow-ghostel-delete-input-region beg end)))))

(defun meow-ghostel-C-k ()
  "Kill from point to the end of input through the terminal.
The vanilla meow command sends a raw line-kill control byte, which the
shell applies at the terminal cursor rather than at point."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-C-k)
    (let* ((end (or (meow-ghostel--input-end) (line-end-position)))
           (beg (min (point) end))
           (text (ghostel--filter-soft-wraps
                  (filter-buffer-substring beg end))))
      (unless (string-empty-p text)
        (let ((select-enable-clipboard meow-use-clipboard))
          (kill-new text)))
      (meow-ghostel-delete-input-region beg end))))

(defun meow-ghostel-C-d ()
  "Forward-delete the character at point through the terminal.
The vanilla meow command sends a raw forward-delete control byte at the
terminal cursor — on an empty input line it reads as end-of-file and
exits the shell."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-C-d)
    (when (meow-ghostel-goto-input-position (point))
      (ghostel--send-encoded "delete" "")
      (meow-ghostel--sync-render))))

(defun meow-ghostel-backspace ()
  "Backward-delete one character through the terminal."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-backspace)
    (when (meow-ghostel-goto-input-position (point))
      (ghostel--send-encoded "backspace" "")
      (meow-ghostel--sync-render))))

;; Thing kills.  `meow-kill-thing' reaches `meow--delete-region' only from
;; the read-only handler of its primary `kill-region'.  In semi-char with a
;; live process ghostel clears `buffer-read-only' (foreign edits are
;; intercepted and forwarded to the PTY instead), so that `kill-region'
;; succeeds against the render and the handler never runs — the kill would
;; land on the kill ring while the shell's line stayed untouched.  Remap the
;; four wrapper commands instead.  The backward pair need their own entries:
;; they reach the forward pair by plain funcall, which no remap intercepts.
;; In line mode the remaps keep the kill off the read-only text around the
;; input.

(defun meow-ghostel--kill-thing (thing arg)
  "Kill ARG THINGs from point through the terminal; ARG may be negative.
The range is clamped to the current input; the killed text still lands
on the kill ring.  In line mode `meow-kill-thing' runs narrowed to the
input."
  (if (meow-ghostel--line-mode-active-p)
      (ghostel--line-mode-in-input (lambda () (meow-kill-thing thing arg)))
    (let* ((origin (point))
           (target (save-excursion (forward-thing thing arg) (point)))
           (clamped (meow-ghostel--clamp (min origin target) (max origin target)))
           (beg (car clamped))
           (end (cdr clamped))
           (text (ghostel--filter-soft-wraps (filter-buffer-substring beg end))))
      (unless (string-empty-p text)
        (let ((select-enable-clipboard meow-use-clipboard))
          (kill-new text)))
      (meow-ghostel-delete-input-region beg end))))

(defun meow-ghostel--thing-kill-p ()
  "Return non-nil when the thing kills need `meow-ghostel--kill-thing'."
  (or (meow-ghostel--active-p) (meow-ghostel--line-mode-active-p)))

(defun meow-ghostel-kill-word (arg)
  "Kill ARG `meow-word-thing's forward through the terminal."
  (interactive "p")
  (if (not (meow-ghostel--thing-kill-p))
      (call-interactively #'meow-kill-word)
    (meow-ghostel--kill-thing meow-word-thing arg)))

(defun meow-ghostel-backward-kill-word (arg)
  "Kill ARG `meow-word-thing's backward through the terminal."
  (interactive "p")
  (if (not (meow-ghostel--thing-kill-p))
      (call-interactively #'meow-backward-kill-word)
    (meow-ghostel--kill-thing meow-word-thing (- arg))))

(defun meow-ghostel-kill-symbol (arg)
  "Kill ARG `meow-symbol-thing's forward through the terminal."
  (interactive "p")
  (if (not (meow-ghostel--thing-kill-p))
      (call-interactively #'meow-kill-symbol)
    (meow-ghostel--kill-thing meow-symbol-thing arg)))

(defun meow-ghostel-backward-kill-symbol (arg)
  "Kill ARG `meow-symbol-thing's backward through the terminal."
  (interactive "p")
  (if (not (meow-ghostel--thing-kill-p))
      (call-interactively #'meow-backward-kill-symbol)
    (meow-ghostel--kill-thing meow-symbol-thing (- arg))))


;; Change

(defun meow-ghostel-change ()
  "Change the selection through the terminal, then enter insert state.
Like `meow-change', the deleted text is not saved to the kill ring.
In line mode the selection is limited to the input."
  (interactive)
  (cond
   ((meow-ghostel--line-mode-active-p)
    (unless (meow-ghostel--line-mode-call #'meow-change)
      (meow-ghostel--switch-to-insert meow-select-on-change)))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-change))
   (t
    (if (not (region-active-p))
        (meow-ghostel--selection-fallback 'meow-change)
      (let* ((clamped (meow-ghostel--clamp (region-beginning) (region-end)))
             (beg (car clamped))
             (end (cdr clamped)))
        (meow--cancel-selection)
        (meow-ghostel-delete-input-region beg end)
        (meow-ghostel--switch-to-insert meow-select-on-change))))))

(defun meow-ghostel-change-char ()
  "Delete the character at point through the terminal, then insert state."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-change-char)
    (when (meow-ghostel-goto-input-position (point))
      (ghostel--send-encoded "delete" "")
      (meow-ghostel--sync-render))
    (meow-ghostel--switch-to-insert meow-select-on-change)))

(defun meow-ghostel-change-save ()
  "Kill the selection through the terminal, then enter insert state.
In line mode the selection is limited to the input."
  (interactive)
  (cond
   ((meow-ghostel--line-mode-active-p)
    (when (and (region-active-p)
               (not (meow-ghostel--line-mode-call #'meow-change-save)))
      (meow-ghostel--switch-to-insert meow-select-on-change)))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-change-save))
   ((region-active-p)
    (meow-ghostel-kill)
    (meow-ghostel--switch-to-insert meow-select-on-change))))


;; Replace

(defun meow-ghostel-replace ()
  "Replace the selection with the current kill through the terminal.
In line mode the selection is limited to the input."
  (interactive)
  (cond
   ((meow-ghostel--line-mode-active-p)
    (meow-ghostel--line-mode-call #'meow-replace))
   ((not (meow-ghostel--active-p))
    (call-interactively #'meow-replace))
   (t
    (if (not (region-active-p))
        (meow-ghostel--selection-fallback 'meow-replace)
      (when-let* ((s (let ((select-enable-clipboard meow-use-clipboard))
                       (string-trim-right (current-kill 0 t) "\n"))))
        (let* ((clamped (meow-ghostel--clamp (region-beginning) (region-end)))
               (beg (car clamped))
               (end (cdr clamped)))
          (meow--cancel-selection)
          (meow-ghostel-replace-input-region beg end s)))))))

(defun meow-ghostel-replace-char ()
  "Replace the character at point with the current kill via the terminal."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-replace-char)
    (unless (eobp)
      (when-let* ((s (let ((select-enable-clipboard meow-use-clipboard))
                       (string-trim-right (current-kill 0 t) "\n"))))
        (meow-ghostel-replace-input-region (point) (1+ (point)) s)))))


;; Yank

(defun meow-ghostel-yank ()
  "Paste the current kill at point via bracketed paste.
Vanilla `meow-yank' resolves its keyboard macro through the local map to
`ghostel-yank', which pastes at the terminal cursor rather than at point."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-yank)
    (when-let* ((text (let ((select-enable-clipboard meow-use-clipboard))
                        (current-kill 0))))
      (meow-ghostel-goto-input-position (point))
      (ghostel--paste-text text))))

(defun meow-ghostel-yank-pop ()
  "Signal that `yank-pop' is unsupported on live terminal input.
The pasted text is echoed by the shell, so the previous paste cannot be
swapped out the way `yank-pop' edits a buffer."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-yank-pop)
    (user-error "Yank-pop not supported in terminal; kill and paste instead")))


;; Comment

(defun meow-ghostel-comment ()
  "Signal that commenting is unsupported on live terminal input.
The vanilla command's M-; keyboard macro resolves through ghostel's
semi-char map to a PTY sender and would type bytes into the shell
\(the render buffer is writable there, so `meow--allow-modify-p'
does not stop `meow-comment')."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-comment)
    (user-error "Comment not supported on live terminal input")))


;; Undo

(defun meow-ghostel-undo ()
  "Cancel the selection and send Ctrl-_ (readline undo)."
  (interactive)
  (if (not (meow-ghostel--active-p))
      (call-interactively #'meow-undo)
    (when (region-active-p)
      (meow--cancel-selection))
    (ghostel--send-encoded "_" "ctrl")))


;; Buffer-edit indirection: `meow--delete-region' / `meow--insert' route
;; through these buffer-local function variables.  They carry the commands
;; not covered by remaps: `meow-swap-grab' and `meow-sync-grab' (via
;; `meow--second-sel-set-string'), and `meow-replace-save' /
;; `meow-replace-pop' — their `meow--allow-modify-p' gate passes in live
;; semi-char, where ghostel clears `buffer-read-only' to intercept
;; foreign edits.

(defun meow-ghostel--delete-region (start end)
  "Delete START..END, PTY-routed in semi-char.
Installed buffer-locally as `meow--delete-region-function'."
  (if (meow-ghostel--active-p)
      (let ((clamped (meow-ghostel--clamp start end)))
        (meow-ghostel-delete-input-region (car clamped) (cdr clamped)))
    (delete-region start end)))

(defun meow-ghostel--insert (&rest args)
  "Insert ARGS at point, PTY-routed in semi-char.
Installed buffer-locally as `meow--insert-function'."
  (if (meow-ghostel--active-p)
      (let ((text (mapconcat (lambda (x) (if (stringp x) x (char-to-string x)))
                             args "")))
        (unless (string-empty-p text)
          (meow-ghostel-goto-input-position (point))
          (ghostel--paste-text text)))
    (apply #'insert args)))


;; ESC routing: terminal vs meow

(defvar-local meow-ghostel--escape-mode nil
  "Buffer-local override for ESC routing.
Initialized from `meow-ghostel-escape' when the minor mode turns on.
Valid values: `auto', `terminal', `meow'.")

(defconst meow-ghostel--escape-modes '(auto terminal meow)
  "Cycle order for `meow-ghostel-toggle-send-escape'.")

(defun meow-ghostel-escape ()
  "Dispatch insert-state ESC based on `meow-ghostel--escape-mode'.
Terminal-bound ESC is sent with `ghostel-send-key'; otherwise
`meow-insert-exit' runs (called directly, so no remap recursion)."
  (interactive)
  (let* ((mode meow-ghostel--escape-mode)
         (to-terminal (or (eq mode 'terminal)
                          (and (eq mode 'auto)
                               (ghostel-alt-screen-p)))))
    (if to-terminal
        (ghostel-send-key "escape")
      (meow-insert-exit))))

(defun meow-ghostel-toggle-send-escape (&optional arg)
  "Cycle or set the ESC routing mode for the current buffer.
Without ARG, cycle `auto' → `terminal' → `meow'.  With numeric prefix 1/2/3
set `auto'/`terminal'/`meow'; other prefixes signal a `user-error'.  The
mode is buffer-local; see `meow-ghostel-escape' for the default."
  (interactive "P")
  (let ((target
         (if arg
             (let ((n (prefix-numeric-value arg)))
               (or (and (> n 0) (nth (1- n) meow-ghostel--escape-modes))
                   (user-error
                    "Invalid prefix %d; use 1 (auto), 2 (terminal), or 3 (meow)"
                    n)))
           (let ((next (cdr (memq meow-ghostel--escape-mode
                                  meow-ghostel--escape-modes))))
             (or (car next) (car meow-ghostel--escape-modes))))))
    (setq meow-ghostel--escape-mode target)
    (message "meow-ghostel ESC mode: %s" target)))


;; Keymap.  Only `[remap meow-*]' bindings and the synthetic events
;; backing the `meow--kbd-*' overrides, never literal keys: meow has
;; no default layout, so remaps route whatever keys the user's
;; `meow-setup' picked through the PTY variants.  This is an ordinary
;; minor-mode map — command remapping is looked up across all active
;; keymaps, and meow's emulation-mode maps bind no `[remap meow-*]'
;; entries, so these apply even though those maps have higher priority.

(defconst meow-ghostel--kbd-overrides
  ;; ghostel's semi-char map binds C-<letter> and M-<printable> to PTY
  ;; senders, so meow's default `meow--kbd-*' sequences would resolve to
  ;; those and type bytes into the shell (`meow-save' would send M-w,
  ;; `meow-next' would browse shell history).  Each variable is pointed
  ;; at a synthetic function-key event bound to COMMAND below, because
  ;; `meow--execute-kbd-macro' only accepts key-sequence strings
  ;; (released meow versions pass the value straight to
  ;; `read-kbd-macro', so a command symbol signals wrong-type-argument).
  '((meow--kbd-backward-char       . backward-char)
    (meow--kbd-forward-char        . forward-char)
    (meow--kbd-backward-line       . previous-line)
    (meow--kbd-forward-line        . meow-ghostel-next-line)
    (meow--kbd-back-to-indentation . meow-ghostel-back-to-indentation)
    (meow--kbd-scoll-up            . scroll-up-command)
    (meow--kbd-scoll-down          . scroll-down-command)
    (meow--kbd-kill-ring-save      . kill-ring-save)
    (meow--kbd-kill-region         . kill-region)
    (meow--kbd-yank                . yank)
    (meow--kbd-yank-pop            . yank-pop)
    (meow--kbd-delete-char         . delete-char)
    (meow--kbd-kill-line           . kill-line)
    (meow--kbd-kill-whole-line     . kill-whole-line)
    (meow--kbd-undo                . undo))
  "Buffer-local `meow--kbd-*' overrides installed by `meow-ghostel-mode'.
Each entry is (VARIABLE . COMMAND); VARIABLE is set to the kbd string
of the synthetic event that `meow-ghostel-mode-map' binds to COMMAND.")

(defun meow-ghostel--kbd-event (variable)
  "Return the synthetic event symbol backing kbd override VARIABLE."
  (intern (concat "meow-ghostel-kbd-"
                  (string-remove-prefix "meow--kbd-" (symbol-name variable)))))

(defvar meow-ghostel-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Synthetic function-key events for the `meow--kbd-*' overrides.
    ;; Never typed; reached only via `key-binding' from
    ;; `meow--execute-kbd-macro'.
    (dolist (override meow-ghostel--kbd-overrides)
      (define-key map (vector (meow-ghostel--kbd-event (car override)))
                  (cdr override)))
    (define-key map [remap meow-insert]          #'meow-ghostel-insert)
    (define-key map [remap meow-append]          #'meow-ghostel-append)
    (define-key map [remap meow-open-below]      #'meow-ghostel-open-below)
    (define-key map [remap meow-open-below-visual]
                #'meow-ghostel-open-below-visual)
    (define-key map [remap meow-open-above]      #'meow-ghostel-open-above)
    (define-key map [remap meow-open-above-visual]
                #'meow-ghostel-open-above-visual)
    (define-key map [remap meow-kill]            #'meow-ghostel-kill)
    (define-key map [remap meow-kill-append]     #'meow-ghostel-kill-append)
    (define-key map [remap meow-kill-whole-line] #'meow-ghostel-kill-whole-line)
    (define-key map [remap meow-kill-word]       #'meow-ghostel-kill-word)
    (define-key map [remap meow-kill-symbol]     #'meow-ghostel-kill-symbol)
    (define-key map [remap meow-backward-kill-word]
                #'meow-ghostel-backward-kill-word)
    (define-key map [remap meow-backward-kill-symbol]
                #'meow-ghostel-backward-kill-symbol)
    (define-key map [remap meow-C-k]             #'meow-ghostel-C-k)
    (define-key map [remap meow-C-d]             #'meow-ghostel-C-d)
    (define-key map [remap meow-backspace]       #'meow-ghostel-backspace)
    ;; Aliases remap separately: a key bound to the alias symbol
    ;; (e.g. qwerty `d' -> `meow-delete') only matches a remap of that
    ;; same symbol, not of the alias target.
    (define-key map [remap meow-delete]          #'meow-ghostel-C-d)
    (define-key map [remap meow-c-d]             #'meow-ghostel-C-d)
    (define-key map [remap meow-c-k]             #'meow-ghostel-C-k)
    (define-key map [remap meow-backward-delete] #'meow-ghostel-backspace)
    (define-key map [remap meow-change]          #'meow-ghostel-change)
    (define-key map [remap meow-change-char]     #'meow-ghostel-change-char)
    (define-key map [remap meow-change-save]     #'meow-ghostel-change-save)
    (define-key map [remap meow-replace]         #'meow-ghostel-replace)
    (define-key map [remap meow-replace-char]    #'meow-ghostel-replace-char)
    (define-key map [remap meow-yank]            #'meow-ghostel-yank)
    (define-key map [remap meow-yank-pop]        #'meow-ghostel-yank-pop)
    (define-key map [remap meow-comment]         #'meow-ghostel-comment)
    (define-key map [remap meow-undo]            #'meow-ghostel-undo)
    (define-key map [remap meow-insert-exit]     #'meow-ghostel-escape)
    map)
  "Keymap for `meow-ghostel-mode'.
Contains only `[remap meow-*]' bindings and the synthetic events
backing `meow-ghostel--kbd-overrides'; see the commentary.")


;; Word boundaries

(defvar-local meow-ghostel--saved-syntax-table nil
  "Syntax table to restore when `meow-ghostel-mode' turns off.
Non-nil only while `meow-ghostel-syntax-table' is installed in this buffer.")

(defun meow-ghostel--realize-word-boundaries (boundaries)
  "Realize BOUNDARIES into `meow-ghostel-syntax-table'.
Boundaries get symbol syntax, so `forward-word' stops at them while
`forward-symbol' spans them; paren or string syntax would make
double-click call `forward-sexp'.  Whitespace keeps whitespace syntax."
  (set-char-table-range meow-ghostel-syntax-table (cons 128 (max-char)) nil)
  (modify-syntax-entry '(?! . ?~) "w" meow-ghostel-syntax-table)
  (dolist (ch (string-to-list boundaries))
    (unless (memq ch '(?\s ?\t ?\n ?\r ?\f ?\v))
      (modify-syntax-entry ch "_" meow-ghostel-syntax-table))))

(defun meow-ghostel--install-word-boundaries ()
  "Realize and install `meow-ghostel-syntax-table' in the current buffer."
  (let ((boundaries (default-value 'meow-ghostel-word-boundaries)))
    (when (and (derived-mode-p 'ghostel-mode)
               (stringp boundaries)
               (not meow-ghostel--saved-syntax-table))
      (meow-ghostel--realize-word-boundaries boundaries)
      (setq meow-ghostel--saved-syntax-table (syntax-table))
      (set-syntax-table meow-ghostel-syntax-table))))

(defun meow-ghostel--restore-word-boundaries ()
  "Restore the syntax table that was current before the meow table."
  (when meow-ghostel--saved-syntax-table
    (set-syntax-table meow-ghostel--saved-syntax-table)
    (kill-local-variable 'meow-ghostel--saved-syntax-table)))


;; Minor mode

(defun meow-ghostel--any-active-elsewhere-p (except-buffer)
  "Return non-nil if any buffer but EXCEPT-BUFFER has `meow-ghostel-mode' on.
Decides whether the global advice can be removed on the last disable."
  (catch 'found
    (dolist (b (buffer-list))
      (when (and (not (eq b except-buffer))
                 (buffer-local-value 'meow-ghostel-mode b))
        (throw 'found t)))))

;;;###autoload
(define-minor-mode meow-ghostel-mode
  "Minor mode for meow integration in ghostel terminal buffers.
Routes meow's editing commands through the terminal PTY and keeps point
aligned with the terminal cursor across meow state transitions.

Enabling installs global advice while any buffer has the mode enabled."
  :lighter nil
  :keymap meow-ghostel-mode-map
  (if meow-ghostel-mode
      (progn
        (setq meow-ghostel--escape-mode meow-ghostel-escape)
        ;; Meow owns selection here (every selection command activates the
        ;; mark), so opt this buffer out of ghostel's keyboard-mark →
        ;; copy-mode switch: otherwise the first `meow-mark-word' flips the
        ;; buffer to copy mode before the PTY-aware commands can run.
        ;; Mouse selection stays governed by `ghostel-mouse-drag-input-mode'.
        (setq-local ghostel-mark-activation-input-mode nil)
        (dolist (hook meow-ghostel--switch-hooks)
          (add-hook hook #'meow-ghostel--sync-readonly-switches nil t))
        (meow-ghostel--sync-readonly-switches)
        (add-hook 'ghostel-readonly-enter-hook
                  #'meow-ghostel--readonly-enter nil t)
        (meow-ghostel--install-word-boundaries)
        (dolist (override meow-ghostel--kbd-overrides)
          (set (make-local-variable (car override))
               (format "<%s>" (meow-ghostel--kbd-event (car override)))))
        (setq-local meow--delete-region-function #'meow-ghostel--delete-region
                    meow--insert-function #'meow-ghostel--insert)
        (add-hook 'meow-insert-enter-hook
                  #'meow-ghostel--insert-enter nil t)
        (add-hook 'meow-insert-exit-hook
                  #'meow-ghostel--cancel-stale-selection nil t)
        ;; Let normal-state navigation roam point off the live cursor
        ;; without the per-redraw anchor snapping it back.  Late, so that
        ;; another function's full veto wins over `keep-point'.
        (add-hook 'ghostel-inhibit-anchor-functions
                  #'meow-ghostel--anchor-inhibit 90 t)
        (advice-add 'ghostel--redraw :around #'meow-ghostel--around-redraw)
        (advice-add 'ghostel--deactivate-repainted-region :before-while
                    #'meow-ghostel--deactivate-repainted-region-p)
        (advice-add 'ghostel--apply-cursor-style :around
                    #'meow-ghostel--override-cursor-style)
        (meow--update-cursor))
    (remove-hook 'meow-insert-enter-hook
                 #'meow-ghostel--insert-enter t)
    (remove-hook 'meow-insert-exit-hook
                 #'meow-ghostel--cancel-stale-selection t)
    (remove-hook 'ghostel-inhibit-anchor-functions
                 #'meow-ghostel--anchor-inhibit t)
    (remove-hook 'ghostel-readonly-enter-hook
                 #'meow-ghostel--readonly-enter t)
    (dolist (hook meow-ghostel--switch-hooks)
      (remove-hook hook #'meow-ghostel--sync-readonly-switches t))
    (kill-local-variable 'ghostel-mark-activation-input-mode)
    (kill-local-variable 'ghostel-prompt-navigation-input-mode)
    (kill-local-variable 'ghostel-point-leave-input-mode)
    (meow-ghostel--restore-word-boundaries)
    (dolist (override meow-ghostel--kbd-overrides)
      (kill-local-variable (car override)))
    (kill-local-variable 'meow--delete-region-function)
    (kill-local-variable 'meow--insert-function)
    (unless (meow-ghostel--any-active-elsewhere-p (current-buffer))
      (advice-remove 'ghostel--redraw #'meow-ghostel--around-redraw)
      (advice-remove 'ghostel--deactivate-repainted-region
                     #'meow-ghostel--deactivate-repainted-region-p)
      (advice-remove 'ghostel--apply-cursor-style
                     #'meow-ghostel--override-cursor-style))))

(provide 'meow-ghostel)
;;; meow-ghostel.el ends here
