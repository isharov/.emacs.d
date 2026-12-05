;;; global-history.el --- One shell history across ghostel, comint and nested shells  -*- lexical-binding: t; -*-

;;; Commentary:

;; comint keeps an input ring per buffer; ghostel is a real pty and keeps
;; none.  `ghostel-shell-history' asks the buffer's own shell (zsh: "fc -R;
;; fc -lnr 1"), which covers the running session and TRAMP hosts -- but not
;; a shell reached through `ssh' or `docker exec' typed *inside* the
;; terminal, whose history lives on the far side.  No package does this:
;; every one of them hooks `comint-send-input', and a pty never goes there.
;;
;; So record submitted lines here instead, from every ghostel and comint
;; buffer, into one savehist-backed list.  The capture point is Return, and
;; the prompt/input boundary is found the way `ghostel-input-start-point'
;; does it, but across a soft-wrapped line: OSC 133 markers when the shell
;; emits them, `ghostel-prompt-regexp' when it does not -- which is exactly
;; the nested ssh/docker case.  With neither, nothing is recorded: junk
;; from `cat', a pager, or an unechoed password prompt is skipped for free.
;;
;; A command can span lines two ways.  Typed line by line, each Return
;; leaves a continuation prompt ("> ", "quote> ", psql's "db-> ") and the
;; line is appended to the entry above it.  Pasted, or edited in zsh's
;; multi-line buffer, the later lines have no prompt at all, so the input
;; runs back to the last prompt above -- unless Return was pressed on a
;; line in between, which makes it input to a running command instead.
;;
;; `history/pick' reads this list *and* the buffer's own history, so a local
;; terminal still offers everything zsh wrote from Ghostty or tmux.
;;
;; Usage, from init.el:
;;
;;   (load "~/.emacs.d/pkgs/global-history.el")   ; before `savehist-mode'
;;   (history/global-setup)
;;
;; Load order matters in one direction only: `history/global' must be
;; defined before `savehist-mode' turns on, because that is when savehist
;; loads its file and setqs the saved value back.  Loading this file at the
;; top of init.el, with the other pkgs, satisfies that.  `history/global-setup'
;; itself can run at any later point.

;;; Code:

(require 'comint)
(require 'seq)
(require 'subr-x)

(declare-function ghostel-alt-screen-p "ghostel")
(declare-function ghostel-command-running-p "ghostel")
(declare-function ghostel--filter-soft-wraps "ghostel")
(declare-function ghostel--regex-prompt-end "ghostel")
(declare-function ghostel-paste-string "ghostel")
(declare-function ghostel-send-string "ghostel")
(declare-function ghostel-shell-history "ghostel-shell")
(declare-function ghostel--line-mode-input-text "ghostel-line-mode")
(declare-function ghostel--line-mode-replace-input "ghostel-line-mode")
(declare-function vertico--update "vertico")
(declare-function vertico--goto "vertico")
(declare-function vertico--exhibit "vertico")
(defvar ghostel--cursor-char-pos)
(defvar ghostel--input-mode)
(defvar vertico--input)
(defvar vertico--index)

;;; Storage

(defcustom history/global-size 10000
  "Maximum number of entries kept in `history/global'."
  :type 'integer
  :group 'shell)

(defcustom history/global-ignore-regexp "\\`\\s-"
  "Input matching this regexp is not recorded.
The default drops space-prefixed lines, like zsh's `HIST_IGNORE_SPACE',
so a secret can be kept out of the history by typing a leading space."
  :type '(choice (const :tag "Record everything" nil) regexp)
  :group 'shell)

(defcustom history/global-max-length 1000
  "Input longer than this many characters is not recorded.
A command line this long is in practice a paste rather than something
typed, and the ones in a shell history tend to be `curl' invocations
carrying cookies and auth tokens -- content worth keeping out of a file
that outlives the session.  Nil records input of any length."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'shell)

(defvar history/global nil
  "Global shell history, newest first.
Persisted by `savehist', which `history/global-setup' registers it with.
The restore survives this `defvar' because savehist loads its file when
`savehist-mode' turns on, which init.el does after loading helpers.el.")

(defun history/global-add (input)
  "Record INPUT in `history/global'; return the entry, nil if skipped.
`add-to-history' does the rest: it drops a repeat of the previous
entry, honours `history-delete-duplicates', and truncates to the
`history-length' property that `history/global-setup' puts on the symbol."
  (let ((entry (string-trim input)))
    (unless (or (string-empty-p entry)
                (and history/global-ignore-regexp
                     (string-match-p history/global-ignore-regexp input))
                (and history/global-max-length
                     (> (length input) history/global-max-length)))
      (add-to-history 'history/global entry)
      entry)))

(defun history/delete-entry (entry)
  "Remove ENTRY from global history and the current buffer's comint ring.
Save the updated ring when it has a history file, and global history
when savehist is enabled."
  (when (and (derived-mode-p 'comint-mode)
             (ring-p comint-input-ring)
             (ring-member comint-input-ring entry))
    (while-let ((index (ring-member comint-input-ring entry)))
      (ring-remove comint-input-ring index))
    (setq comint-input-ring-index nil)
    (comint-write-input-ring))
  (setq history/global (delete entry history/global))
  (when (bound-and-true-p savehist-mode) (savehist-save)))

;;; Capture

;; A command longer than the terminal is wide wraps onto further rows, and
;; by the time Return is pressed the cursor sits on the last of them --
;; which has no prompt, so `ghostel-input-start-point' (cursor row only)
;; finds nothing and the command was dropped.  ghostel marks the newlines
;; it inserts for a soft wrap with `ghostel-wrap', so the logical line can
;; be put back together around the cursor.

(defun history/ghostel--wrap-newline-p (pos)
  "Non-nil when POS holds a newline that ghostel inserted for a soft wrap."
  (and pos (eq (char-after pos) ?\n) (get-text-property pos 'ghostel-wrap)))

(defun history/ghostel--logical-bol (pos)
  "Start of the first row of the soft-wrapped line that POS is on."
  (save-excursion
    (goto-char pos)
    (while (and (> (line-beginning-position) (point-min))
                (history/ghostel--wrap-newline-p (1- (line-beginning-position))))
      (forward-line -1))
    (line-beginning-position)))

(defun history/ghostel--logical-eol (pos)
  "End of the last row of the soft-wrapped line that POS is on."
  (save-excursion
    (goto-char pos)
    (while (history/ghostel--wrap-newline-p (line-end-position))
      (forward-line 1))
    (line-end-position)))

(defun history/ghostel--line-above (bol)
  "Start of the soft-wrapped line above the one starting at BOL, or nil."
  (when (> bol (point-min))
    (history/ghostel--logical-bol (1- bol))))

(defun history/ghostel--text (start end)
  "The input between START and END, as it would have been typed.
Soft wraps are joined back up; hard newlines -- one per input line --
stay, with the padding the terminal leaves at the end of each removed."
  (mapconcat #'string-trim-right
             (split-string (substring-no-properties
                            (ghostel--filter-soft-wraps (buffer-substring start end)))
                           "\n")
             "\n"))

(defun history/ghostel--unhide (start)
  "Back START up over a space the user typed after the prompt.
`ghostel-prompt-regexp' ends in `[  ]*', so it swallows every space
after the prompt sigil -- including one the user typed to hide the
command.  Hand back all but the prompt's own separator so
`history/global-ignore-regexp' can still see it.  Under OSC 133 nothing
is over-consumed and this is a no-op."
  (let ((eaten (save-excursion
                 (goto-char start)
                 (- (skip-chars-backward "  ")))))
    (- start (max 0 (1- eaten)))))

(defcustom history/continuation-prompt-regexp
  "\\(?:[a-z ]*>\\|[^ \n]*[-'\"(*]>\\|\\.\\.\\.\\) "
  "Regexp matching a continuation prompt at the start of a row.
What a shell or REPL shows when Return did not finish the command:
bash's \"> \", zsh's \"quote> \" and \"for> \", psql's \"db-> \" and
\"db'> \", Python's \"... \".  A line there is appended to the entry
the line above it recorded, instead of becoming an entry of its own."
  :type 'regexp
  :group 'shell)

(defun history/ghostel--prompt (bol limit)
  "Classify the prompt on the soft-wrapped line starting at BOL.
Return (primary . INPUT-START) or (continuation . INPUT-START), nil when
the line has no prompt, and `scrolled' for a line readline has scrolled
sideways.  LIMIT bounds the search for an OSC 133 prompt char.

That last case is a row starting with \"<\": readline's horizontal-scroll
mode, which it falls back to when the terminal type is unknown on the far
side (an ssh hop that lacks the terminfo entry).  The start of the
command has scrolled off and is nowhere in the buffer.

Without OSC 133, `ghostel-prompt-regexp' alone would read the \"->>\" in
a line of SQL as a prompt, so a regexp prompt has to end in a space."
  (let ((pos limit))
    (while (and (> pos bol)
                (not (get-text-property (1- pos) 'ghostel-prompt)))
      (setq pos (1- pos)))
    (cond
     ((eq (char-after bol) ?<) 'scrolled)
     ((save-excursion
        (goto-char bol)
        (looking-at history/continuation-prompt-regexp))
      (cons 'continuation (match-end 0)))
     ((> pos bol) (cons 'primary pos))
     (t (let ((end (ghostel--regex-prompt-end bol)))
          (when (and end (memq (char-before end) '(?\s ? )))
            (cons 'primary (history/ghostel--unhide end))))))))

(defvar-local history/ghostel--last-return nil
  "(LINE . ENTRY) for the last Return pressed in this buffer.
LINE is the text of the line it was pressed on and ENTRY what that
recorded, nil for nothing.  The text and not a marker, because ghostel
rewrites the rows on screen and a marker into them does not survive.")

(defun history/ghostel--returned-p (bol)
  "Non-nil when the last Return was pressed on the line starting at BOL."
  (and history/ghostel--last-return
       (equal (car history/ghostel--last-return)
              (buffer-substring-no-properties
               bol (history/ghostel--logical-eol bol)))))

(defun history/ghostel--input-above (bol)
  "Input start of the nearest primary prompt above BOL, or nil.
For input that runs over several lines without a prompt on each: a
multi-line paste, or zsh's editing buffer.  Gives up at a line Return
was pressed on, since everything below that went to whatever the
command reads -- `cat', a here-doc, a password prompt -- and after 100
lines."
  (let ((row bol) (budget 100) start)
    (while (and (not start)
                (> (setq budget (1- budget)) 0)
                (setq row (history/ghostel--line-above row))
                (not (history/ghostel--returned-p row)))
      (pcase (history/ghostel--prompt row (history/ghostel--logical-eol row))
        ('scrolled (setq budget 0))
        (`(primary . ,s) (setq start s))))
    start))

(defun history/ghostel--submitted-input ()
  "Return (INPUT . FRAGMENT) for what Return is about to submit, or nil.
INPUT is the whole command, nil when none can be located -- see the
commentary above.  FRAGMENT is the entry an earlier Return recorded for
the command's first lines, which INPUT supersedes.  Nil altogether while
a fullscreen TUI owns the screen."
  (when (and (derived-mode-p 'ghostel-mode)
             (not (ghostel-alt-screen-p))
             ghostel--cursor-char-pos)
    (let* ((cursor ghostel--cursor-char-pos)
           (bol (history/ghostel--logical-bol cursor))
           (eol (history/ghostel--logical-eol cursor))
           (above (history/ghostel--line-above bol))
           (prior (and above (history/ghostel--returned-p above)
                       (cdr history/ghostel--last-return))))
      (pcase (history/ghostel--prompt bol cursor)
        ('scrolled nil)
        ;; Only a continuation of the line right above: a REPL whose
        ;; primary prompt is "> " prints output in between.
        (`(continuation . ,start)
         (let ((line (history/ghostel--text start eol)))
           (if prior
               (cons (concat prior "\n" line) prior)
             (list line))))
        (`(primary . ,start) (list (history/ghostel--text start eol)))
        ;; A prompt-less line is more input only while the shell itself
        ;; is reading it.  With a command running it is that command's
        ;; prompt -- "Proceed? [y/N]" -- and the walk up would take its
        ;; output for input, back to anything the prompt regexp matches
        ;; (the "> " in a printed "<any branch> ").  This gives up a
        ;; multi-line paste into a nested ssh shell, which runs as a
        ;; command too.
        ((guard (ghostel-command-running-p)) nil)
        (_ (unless (and above (history/ghostel--returned-p above))
             (when-let* ((start (history/ghostel--input-above bol)))
               (list (history/ghostel--text start eol)))))))))

(defun history/ghostel-record-return (&rest _)
  "Record the prompt line when Return is what is being sent to the pty.
Advice on `ghostel--send-event', which handles every key in char and
semi-char mode, so it has to filter for Return itself."
  (when (and (memq (event-basic-type last-command-event) '(?\r return))
             (derived-mode-p 'ghostel-mode)
             ghostel--cursor-char-pos)
    (let* ((bol (history/ghostel--logical-bol ghostel--cursor-char-pos))
           (line (buffer-substring-no-properties
                  bol (history/ghostel--logical-eol bol)))
           (input (history/ghostel--submitted-input))
           (entry (and (car input) (history/global-add (car input)))))
      ;; The fragment goes only once the whole command is in.
      (when (and entry (cdr input))
        (setq history/global (delete (cdr input) history/global)))
      (setq history/ghostel--last-return (cons line entry)))))

(defun history/ghostel-record-line-mode (&rest _)
  "Record the line-mode input.  Advice on `ghostel-line-mode-send'.
Line mode owns its input in the buffer, so it never reaches
`ghostel--send-event' as a Return."
  (history/global-add (ghostel--line-mode-input-text)))

(defun history/comint-record (input)
  "Record INPUT, submitted in a comint buffer.
For `comint-input-filter-functions', which runs in every comint-derived
mode, so remote `shell' buffers land in the global history too.  Password
prompts bypass this hook -- `comint-send-invisible' calls
`comint-input-sender' directly -- so they cannot leak in."
  (history/global-add input))

(defun history/global-setup ()
  "Start recording every shell line into the global history."
  (require 'savehist)
  ;; `history-length' is 100 globally; this one wants far more.
  (put 'history/global 'history-length history/global-size)
  (add-to-list 'savehist-additional-variables 'history/global)
  (advice-add 'ghostel--send-event :before #'history/ghostel-record-return)
  (with-eval-after-load 'ghostel-line-mode
    (advice-add 'ghostel-line-mode-send :before #'history/ghostel-record-line-mode))
  (add-hook 'comint-input-filter-functions #'history/comint-record))

;;; Backfill

(defun history/global--strip-timestamp (entry)
  "Strip zsh EXTENDED_HISTORY metadata from ENTRY.
With that option set zsh writes \": <seconds>:<elapsed>;<command>\"
instead of the bare command."
  (if (string-match "\\`: [0-9]+:[0-9]+;" entry)
      (substring entry (match-end 0))
    entry))

(defun history/global--file-entries (file)
  "Return FILE's history entries, newest first.
comint history files and a shell HISTFILE are both oldest-first with one
entry per line; in a zsh file a trailing backslash continues the entry
onto the next line, which is how it stores a multi-line command.  The
per-entry metadata the shells can be configured to write -- zsh's
EXTENDED_HISTORY prefix, bash's HISTTIMEFORMAT comment line -- is
dropped, so a remote host with either option set still parses."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)          ; auto-detect: histfiles are not always clean UTF-8
      (let (entries pending)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (cond
             ;; bash with HISTTIMEFORMAT stamps a "#<seconds>" line of its
             ;; own before each entry.
             ((and (null pending) (string-match-p "\\`#[0-9]+\\'" line)))
             ((string-suffix-p "\\" line)
              (setq pending (concat pending (substring line 0 -1) "\n")))
             (t
              (push (history/global--strip-timestamp (concat pending line))
                    entries)                         ; reading forward ends newest first
              (setq pending nil))))
          (forward-line 1))
        (when pending (push pending entries))
        entries))))

(defun history/global-backfill (&optional include-histfile)
  "Seed `history/global' from the history files that predate it.
Reads the per-buffer comint rings `comint/turn-on-history' leaves in
`user-emacs-directory' -- which carry every remote `shell' session, and
are reachable no other way once the buffer is gone.

With a prefix argument INCLUDE-HISTFILE, also read the shell's own
HISTFILE.  That one is redundant in a local terminal, where
`history/candidates' already queries the live shell, but it does make
those commands reachable from a remote buffer.

Existing entries keep their position and backfilled ones go behind them,
deduplicated and truncated to `history/global-size'."
  (interactive "P")
  (let* ((files (append
                 (file-expand-wildcards
                  (expand-file-name ".inferior-*-history" user-emacs-directory))
                 (when include-histfile
                   (list (or (getenv "HISTFILE")
                             (expand-file-name "~/.zsh_history"))))))
         (found (mapcan #'history/global--file-entries files))
         ;; Same gate as live capture, so the cap and the ignore regexp
         ;; apply to what comes off disk too.
         (clean (seq-filter
                 (lambda (e)
                   (and (not (string-empty-p e))
                        (not (and history/global-ignore-regexp
                                  (string-match-p history/global-ignore-regexp e)))
                        (or (null history/global-max-length)
                            (<= (length e) history/global-max-length))))
                 (mapcar #'string-trim found)))
         (before (length history/global)))
    ;; Trailing nil so `delete-dups' cannot splice `history/global' itself.
    (setq history/global
          (seq-take (delete-dups (append history/global clean nil))
                    history/global-size))
    (when (bound-and-true-p savehist-mode) (savehist-save))
    (message "Backfill: %d entries in %d file(s), %d new; history %d -> %d"
             (length clean) (length files)
             (- (length history/global) before)
             before (length history/global))))

;;; Retrieval

(defcustom history/shell-history-files
  '("~/.zsh_history" "~/.bash_history" "~/.histfile" "~/.ash_history")
  "History files tried, in order, when the shell cannot answer for itself.
Read relative to the terminal's host, so on a TRAMP buffer these are
the remote user's files.  The first readable one wins."
  :type '(repeat string)
  :group 'shell)

(defun history/shell--histfile-entries ()
  "Entries from the first readable `history/shell-history-files', or nil.
Resolved on the buffer's host: `insert-file-contents' goes through
TRAMP for a remote `default-directory', so no remote process is
involved -- only what the shell has already flushed to disk."
  (let ((host (or (file-remote-p default-directory) "")))
    (seq-some (lambda (name)
                (let ((file (concat host name)))
                  (and (file-readable-p file)
                       (history/global--file-entries file))))
              history/shell-history-files)))

(defun history/shell-history ()
  "The current buffer's own shell history, newest first, or nil.
For a terminal, `ghostel-shell-history' is the better answer: it asks
the live shell, so it has the running session's commands and not just
what has been flushed to disk.  It needs ghostel to have recognized the
shell though, and on a remote host that runs through `getent passwd'
and then an interactive shell over TRAMP -- both of which come back
empty-handed on a trimmed-down image, leaving `M-r' with nothing but
the global history.  Fall back to the history file, which needs
neither."
  (cond
   ((derived-mode-p 'ghostel-mode)
    (let (failure)
      (or (condition-case err
              (ghostel-shell-history)
            (error (setq failure err) nil))
          (history/shell--histfile-entries)
          (progn
            (when failure
              (message "No shell history here: %s"
                       (error-message-string failure)))
            nil))))
   ((and (derived-mode-p 'comint-mode) (ring-p comint-input-ring))
    (ring-elements comint-input-ring))))

(defun history/candidates (&optional global-only)
  "Merged history for the current buffer, newest first, deduplicated.
Merges the buffer's own history -- see `history/shell-history' -- with
everything ever recorded globally.  GLOBAL-ONLY skips the buffer's own,
which for a terminal means skipping a subprocess (and, on TRAMP, a
round trip).

Neither list has timestamps, so the merge goes by where they meet.
Local entries above the first one the global history also has were run
outside Emacs (Ghostty, tmux) after anything recorded here, so they
lead; then the global history, which is in true recency order for
everything typed in Emacs -- including nested ssh/docker shells the
local one never sees; then the rest of the local history.  Putting all
of the local history first instead buries a command just run over ssh
behind thousands of older local ones."
  (let* ((local (unless global-only (history/shell-history)))
         (seen (make-hash-table :test #'equal :size (length history/global))))
    (dolist (e history/global) (puthash e t seen))
    (let ((fresh (seq-take-while (lambda (e) (not (gethash e seen))) local)))
      ;; Trailing nil forces `append' to copy: `delete-dups' is destructive
      ;; and would otherwise cut entries out of `history/global' itself.
      (delete-dups (append fresh history/global
                           (nthcdr (length fresh) local) nil)))))

(defvar-local history/picker--delete-function nil
  "Function deleting an entry from the current picker's completion table.")

(defun history/delete-candidate ()
  "Delete the selected history candidate without leaving the picker.
Bound to C-c C-d only in `history/pick'."
  (interactive)
  (unless history/picker--delete-function
    (user-error "Use this command inside the history picker"))
  ;; Consult provides adapters for Vertico and other completion UIs.  The
  ;; selected candidate can differ from the text typed in the minibuffer.
  (let ((entry (run-hook-with-args-until-success
                'consult--completion-candidate-hook))
        (index (and (bound-and-true-p vertico--input) vertico--index)))
    (unless (stringp entry) (user-error "No history candidate selected"))
    (funcall history/picker--delete-function (substring-no-properties entry))
    (if index
        (progn
          ;; The deleted candidate can no longer anchor Vertico's selection.
          ;; Recompute synchronously, then keep its row (or the new last row).
          ;; Do not interrupt the update when another deletion is queued.
          (setq vertico--input t)
          (vertico--update)
          (vertico--goto index)
          (vertico--exhibit))
      (run-hooks 'consult--completion-refresh-hook))
    (minibuffer-message " [History entry deleted]")))

(defun history/pick (&optional global-only)
  "Pick a command from the shell history and put it at the prompt.
The command is typed but not sent, so it can still be edited.  With a
prefix argument GLOBAL-ONLY, offer only the global history.
Use C-c C-d to delete the selected candidate, keeping the picker open.
Also removes matching entries from the source buffer's comint input ring.
Terminal shell history is managed externally; its entries may reappear."
  (interactive "P")
  (require 'consult)
  (let* ((source-buffer (current-buffer))
         (cmds (history/candidates global-only))
         (cmd (minibuffer-with-setup-hook
                  (:append
                   (lambda ()
                     (use-local-map
                      (define-keymap :parent (current-local-map)
                        "C-c C-d" #'history/delete-candidate))
                     (setq-local history/picker--delete-function
                                 (lambda (entry)
                                   (unless (member entry cmds)
                                     (user-error "No history candidate selected"))
                                   (with-current-buffer source-buffer
                                     (history/delete-entry entry))
                                   (setq cmds (delete entry cmds))))))
                (completing-read
                 "History (C-c C-d deletes): "
                 (lambda (str pred action)
                   (if (eq action 'metadata)
                       '(metadata (display-sort-function . identity))
                     (complete-with-action action cmds str pred)))
                 nil t))))
    (cond
     ((eq (bound-and-true-p ghostel--input-mode) 'line)
      (ghostel--line-mode-replace-input cmd))
     ;; Bracketed paste, or every newline in a multi-line command would
     ;; run what precedes it.
     ((derived-mode-p 'ghostel-mode)
      (if (string-search "\n" cmd)
          (ghostel-paste-string cmd)
        (ghostel-send-string cmd)))
     ((derived-mode-p 'comint-mode)
      (delete-region (comint-line-beginning-position) (point-max))
      (insert cmd))
     (t (insert cmd)))))

(defalias 'ghostel/history #'history/pick)

(provide 'global-history)

;;; global-history.el ends here
