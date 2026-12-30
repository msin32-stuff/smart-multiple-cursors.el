;;; mc-heuristics.el --- Guess whether a command is per-cursor or global  -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; When a command is in neither the run-once nor the run-for-all list, this
;; file scores it.  A positive score means "do this at every cursor", a
;; negative score means "this acts on the buffer, window, file or Emacs as a
;; whole, so do it once".  A score closer to zero than
;; `mc/heuristic-confidence-threshold' is "weak", and
;; `mc/weak-heuristic-action' decides what happens.
;;
;; The evidence comes from two places:
;;
;; - What the command did when it ran for the real cursor (edited near point,
;;   edited far away, moved point, marked a region, switched windows, ...).
;; - What can be read off the command without running it: its name, its
;;   `interactive' form, its symbol properties and the functions it calls.
;;
;; `M-x mc/explain-last-command' shows the evidence behind the last decision.

;;; Code:

(require 'cl-lib)

(declare-function mc/num-cursors "multiple-cursors-core")
(declare-function mc/all-fake-cursors "multiple-cursors-core")

(defcustom mc/heuristic-confidence-threshold 2.0
  "How far from zero a score must be before the heuristic trusts it.
Raise it to make more commands count as weak.  A very large value
together with `mc/weak-heuristic-action' set to `prompt' asks about
every unknown command."
  :type 'number
  :group 'multiple-cursors)

(defcustom mc/weak-heuristic-action 'once
  "What to do with an unknown command when the heuristic is unsure.
`once'   run it for the real cursor only (safe, the default)
`all'    run it for every cursor
`prompt' ask, and remember the answer in `mc/list-file'"
  :type '(choice (const :tag "Run once" once)
                 (const :tag "Run for all cursors" all)
                 (const :tag "Ask and remember" prompt))
  :group 'multiple-cursors)

(defcustom mc/heuristic-local-lines 10
  "An edit reaching further than this many lines from point may be global.
Edits inside the blank-line delimited block around the cursor are
always considered local."
  :type 'integer
  :group 'multiple-cursors)

(defcustom mc/heuristic-announce 'weak
  "When to say in the echo area what the heuristic decided.
nil never, `weak' only when it was unsure, t every time.  Nothing
is shown if the command printed a message of its own."
  :type '(choice (const :tag "Never" nil)
                 (const :tag "When unsure" weak)
                 (const :tag "Always" t))
  :group 'multiple-cursors)

;;; Observing what the command did

(cl-defstruct (mc--snapshot (:constructor mc--make-snapshot))
  command buffer point anchor-beg anchor-end block-beg block-end mark region
  chars-tick modiff modified kill window windows frames window-start
  major-mode read-only narrowed file minor-modes buffers messages-tick
  minibuffer-reads cursors others neighbours size other-ticks)

(defvar mc--snapshot nil "State taken just before the command being judged.")
(defvar mc--change-outside nil "Set when a change missed the cursor's block.")
(defvar mc--change-spill nil "Set when a change crossed the cursor's block.")
(defvar mc--change-reach 0 "Most lines between a change and the cursor.")
(defvar mc--change-covered nil "Cursors on other lines whose line was changed.")
(defvar mc--change-removed 0 "Characters deleted or overwritten so far.")
(defvar mc--minibuffer-reads 0 "Counts minibuffer entries.")
(defvar mc--ran-keyboard-macro nil "Set when the command ran a keyboard macro.")
(defvar mc--last-decision nil
  "Plist describing the most recent heuristic decision.")

(defun mc--count-minibuffer-read ()
  (cl-incf mc--minibuffer-reads))
(add-hook 'minibuffer-setup-hook #'mc--count-minibuffer-read)

(defun mc--edit-is-wide-p ()
  "Non-nil if what the command edited was not local to the cursor."
  (or mc--change-outside
      (and mc--change-spill
           (> mc--change-reach mc/heuristic-local-lines))
      ;; The command already worked on the other cursors' lines, so running it
      ;; there would do the job twice.  One line just above or below is allowed:
      ;; transposing or joining lines does that.
      (cdr mc--change-covered)
      (and mc--change-covered
           (or (not (memq (car mc--change-covered)
                          (mc--snapshot-neighbours mc--snapshot)))
               ;; or most of the buffer was rewritten
               (>= (* 4 mc--change-removed)
                   (* 3 (mc--snapshot-size mc--snapshot)))))))

(defun mc--record-change (beg end)
  "Note where the text BEG..END, about to change, lies relative to the cursor.
This runs before the change: afterwards a deletion has no extent."
  (when (and mc--snapshot (not (mc--edit-is-wide-p)))
    (let ((bbeg (marker-position (mc--snapshot-block-beg mc--snapshot)))
          (bend (marker-position (mc--snapshot-block-end mc--snapshot)))
          (abeg (marker-position (mc--snapshot-anchor-beg mc--snapshot)))
          (aend (marker-position (mc--snapshot-anchor-end mc--snapshot))))
      (cl-incf mc--change-removed (- end beg))
      ;; Judged on the lines as they are now: markers collapse as text goes.
      (save-excursion
        (save-match-data
          (let ((from (progn (goto-char beg) (line-beginning-position)))
                (to (progn (goto-char (if (< beg end) (1- end) beg))
                           (line-end-position))))
            (dolist (cursor (mc--snapshot-others mc--snapshot))
              (let ((pos (marker-position (overlay-get cursor 'point))))
                (when (and pos (<= from pos to))
                  (cl-pushnew cursor mc--change-covered)))))))
      (cond
       ((or (< end bbeg) (> beg (1+ bend)))
        (setq mc--change-outside t))
       ((or (< beg bbeg) (> end (1+ bend)))
        (setq mc--change-spill t)
        (save-match-data
          (setq mc--change-reach
                (max mc--change-reach
                     (if (< beg abeg) (count-lines beg abeg) 0)
                     (if (> end aend) (count-lines aend end) 0)))))))))

(defun mc--block-bounds (beg end)
  "Return the blank-line delimited block around BEG..END."
  (save-excursion
    (save-match-data
      (cons (progn (goto-char beg)
                   (forward-line 0)
                   (if (re-search-backward "^[ \t]*$" nil t)
                       (line-beginning-position 2)
                     (point-min)))
            (progn (goto-char end)
                   (end-of-line)
                   (if (re-search-forward "^[ \t]*$" nil t)
                       (match-beginning 0)
                     (point-max)))))))

(defun mc--active-minor-modes ()
  (let (active)
    (dolist (mode minor-mode-list)
      (when (and (not (memq mode '(multiple-cursors-mode transient-mark-mode
                                                         rectangle-mark-mode)))
                 (boundp mode) (symbol-value mode))
        (push mode active)))
    active))

(defun mc--window-layout ()
  (mapcar (lambda (w) (cons w (window-buffer w)))
          (window-list nil 'no-minibuffer)))

(defun mc--other-buffer-ticks ()
  "Return (BUFFER . TICK) for the other buffers a command might write to.
Hidden buffers, *Messages* and process buffers are left out: they
change for reasons that say nothing about the command."
  (let (ticks)
    (dolist (buf (buffer-list))
      (unless (or (eq buf (current-buffer))
                  (string-prefix-p " " (buffer-name buf))
                  (equal (buffer-name buf) "*Messages*")
                  (get-buffer-process buf))
        (push (cons buf (buffer-chars-modified-tick buf)) ticks)))
    ticks))

(defun mc--messages-tick ()
  (let ((buf (get-buffer "*Messages*")))
    (if buf (buffer-modified-tick buf) 0)))

(defun mc/heuristic-release ()
  "Stop watching the current command and free its markers."
  (when mc--snapshot
    (when (buffer-live-p (mc--snapshot-buffer mc--snapshot))
      (with-current-buffer (mc--snapshot-buffer mc--snapshot)
        (remove-hook 'before-change-functions #'mc--record-change t)))
    (dolist (m (list (mc--snapshot-point mc--snapshot)
                     (mc--snapshot-anchor-beg mc--snapshot)
                     (mc--snapshot-anchor-end mc--snapshot)
                     (mc--snapshot-block-beg mc--snapshot)
                     (mc--snapshot-block-end mc--snapshot)))
      (when (markerp m) (set-marker m nil))))
  (setq mc--snapshot nil
        mc--change-outside nil mc--change-spill nil
        mc--change-reach 0
        mc--change-covered nil mc--change-removed 0))

(defun mc--cursors-off-lines (beg end)
  "Return (OTHERS . NEIGHBOURS) for the lines from BEG to END.
OTHERS are the fake cursors that are not on those lines.  NEIGHBOURS
are the ones among them on the line just above or just below."
  (save-excursion
    (let* ((first (progn (goto-char beg) (line-beginning-position)))
           (above (line-beginning-position 0))
           (last (progn (goto-char end) (line-end-position)))
           (below (line-end-position 2))
           others neighbours)
      (dolist (cursor (mc/all-fake-cursors))
        (let ((pos (marker-position (overlay-get cursor 'point))))
          (unless (<= first pos last)
            (push cursor others)
            (when (<= above pos below)
              (push cursor neighbours)))))
      (cons others neighbours))))

(defun mc/heuristic-prepare (command)
  "Record the state before COMMAND runs."
  (mc/heuristic-release)
  (setq mc--ran-keyboard-macro nil)
  (let* ((active (region-active-p))
         (beg (if active (region-beginning) (point)))
         (end (if active (region-end) (point)))
         (block (mc--block-bounds beg end))
         (off-lines (mc--cursors-off-lines beg end)))
    (setq mc--snapshot
          (mc--make-snapshot
           :command command
           :buffer (current-buffer)
           :point (copy-marker (point))
           :anchor-beg (copy-marker beg)
           :anchor-end (copy-marker end t)
           :block-beg (copy-marker (car block))
           :block-end (copy-marker (cdr block) t)
           :mark (mark t)
           :region active
           :chars-tick (buffer-chars-modified-tick)
           :modiff (buffer-modified-tick)
           :modified (buffer-modified-p)
           :kill (car kill-ring)
           :window (selected-window)
           :windows (mc--window-layout)
           :frames (length (frame-list))
           :window-start (window-start)
           :major-mode major-mode
           :read-only buffer-read-only
           :narrowed (buffer-narrowed-p)
           :file buffer-file-name
           :minor-modes (mc--active-minor-modes)
           :buffers (buffer-list)
           :messages-tick (mc--messages-tick)
           :minibuffer-reads mc--minibuffer-reads
           :cursors (mc/num-cursors)
           :others (car off-lines)
           :neighbours (cdr off-lines)
           :size (- (point-max) (point-min))
           :other-ticks (mc--other-buffer-ticks))))
  (add-hook 'before-change-functions #'mc--record-change nil t))

(defun mc--new-visible-buffers (old)
  (cl-remove-if (lambda (buf)
                  (or (memq buf old)
                      (string-prefix-p " " (buffer-name buf))))
                (buffer-list)))

(defun mc--observed-evidence (m-x)
  "Return a list of (WEIGHT REASON) from what the command just did.
M-X is non-nil when the command was started with `execute-extended-command'."
  (let ((s mc--snapshot)
        evidence)
    (cl-flet ((note (weight reason) (push (list weight reason) evidence)))
      (cond
       (mc--ran-keyboard-macro
        (note -100 "ran a keyboard macro, whose commands are handled one by one"))
       ((not s))
       ((not (eq (current-buffer) (mc--snapshot-buffer s)))
        (note -100 "switched to another buffer"))
       ((/= (mc/num-cursors) (mc--snapshot-cursors s))
        (note -100 "added or removed cursors"))
       (t
        (let* ((edited (/= (buffer-chars-modified-tick)
                           (mc--snapshot-chars-tick s)))
               (killed (not (eq (car kill-ring) (mc--snapshot-kill s))))
               (region (region-active-p))
               (moved (/= (point) (mc--snapshot-point s)))
               (marked (and region
                            (or (not (mc--snapshot-region s))
                                (not (eql (mark t) (mc--snapshot-mark s)))
                                moved)))
               (global nil))
          ;; Changes to Emacs or to the buffer as an object
          (unless (and (eq (selected-window) (mc--snapshot-window s))
                       (equal (mc--window-layout) (mc--snapshot-windows s))
                       (= (length (frame-list)) (mc--snapshot-frames s)))
            (setq global t)
            (note -6 "changed which windows or frames are shown"))
          (unless (and (eq major-mode (mc--snapshot-major-mode s))
                       (eq buffer-read-only (mc--snapshot-read-only s))
                       (eq (buffer-narrowed-p) (mc--snapshot-narrowed s))
                       (equal buffer-file-name (mc--snapshot-file s)))
            (setq global t)
            (note -6 "changed the buffer's mode, narrowing, file or read-only state"))
          (unless (equal (mc--active-minor-modes) (mc--snapshot-minor-modes s))
            (setq global t)
            (note -5 "toggled a minor mode"))
          (when (and (mc--snapshot-modified s) (not (buffer-modified-p)))
            (setq global t)
            (note -6 "saved the buffer or cleared its modified flag"))
          (when (and (not edited)
                     (cl-some (lambda (entry)
                                (and (buffer-live-p (car entry))
                                     (/= (cdr entry)
                                         (buffer-chars-modified-tick (car entry)))))
                              (mc--snapshot-other-ticks s)))
            (setq global t)
            (note -4 "wrote to another buffer instead"))
          (when (mc--new-visible-buffers (mc--snapshot-buffers s))
            (setq global t)
            (note -3 "created a buffer"))
          ;; What happened at the cursor
          (cond
           (edited
            (if (mc--edit-is-wide-p)
                (note -6 "edited text away from the cursor")
              (note 5 "edited text at the cursor")))
           ((not (eql (window-start) (mc--snapshot-window-start s)))
            (note -4 "scrolled the window"))
           (marked
            (if (and (<= (region-beginning) (point-min))
                     (>= (region-end) (point-max)))
                (note -6 "selected the whole buffer")
              (note 3 "selected a region")))
           (killed
            (note 3 "copied to the kill ring"))
           (moved
            (cond
             ((and (not region)
                   (eql (mark t) (marker-position (mc--snapshot-point s)))
                   (not (eql (mark t) (mc--snapshot-mark s))))
              (note -4 "jumped, leaving the mark behind"))
             ((or (= (point) (point-min)) (= (point) (point-max)))
              (note -1 "moved to an end of the buffer"))
             (t (note 3 "moved point"))))
           ((/= (buffer-modified-tick) (mc--snapshot-modiff s))
            (note 0.5 "changed text properties"))
           ((and (mc--snapshot-region s) (not region))
            (note 0.5 "deactivated the region"))
           ((and (not global)
                 (/= (mc--messages-tick) (mc--snapshot-messages-tick s)))
            (note -1.5 "only reported something")))
          (when (> (- mc--minibuffer-reads (mc--snapshot-minibuffer-reads s))
                   (if m-x 1 0))
            (if (or edited killed moved marked global)
                (note -1 "asked for input in the minibuffer")
              ;; also what an aborted prompt looks like
              (note -6 "asked for input but changed nothing here"))))))
    (nreverse evidence))))

;;; Reading the command itself

(defconst mc--once-words
  '((8 "query" "isearch")          ; loops that ask as they go
    (3 "window" "windows" "frame" "frames" "buffer" "buffers" "file" "files"
       "directory" "dired" "project" "magit" "git" "vc" "save" "write" "find"
       "visit" "switch" "describe" "help" "customize" "compile" "recompile"
       "grep" "occur" "display" "toggle" "quit" "exit" "abort" "scroll"
       "recenter" "eval" "load" "package" "shell" "goto" "search" "theme" "font" "zoom" "export" "revert" "rename" "bookmark"
       "apropos" "info" "man" "mail" "agenda" "calendar" "capture" "xref"
       "imenu" "jump" "avy" "server" "process" "session" "workspace" "desktop"
       "config" "restart" "global" "diff" "ediff")
    (2 "show" "count" "what" "stats" "setup" "preview" "browse" "view" "reload"
       "refresh" "macro" "kmacro" "repeat" "version" "check" "test" "build"
       "send" "fetch" "pull" "commit" "debug" "narrow" "widen" "lock"
       "format" "cleanup" "clean" "whitespace" "everywhere" "open" "hide"
       "fold" "run")
    (1 "all" "replace"))
  "Words in a command name that suggest it acts on something global.")

(defconst mc--cursor-words
  '("forward" "backward" "insert" "delete" "kill" "yank" "upcase" "downcase"
    "capitalize" "transpose" "indent" "unindent" "dedent" "outdent" "comment"
    "uncomment" "newline" "join" "backspace" "electric" "wrap" "unwrap"
    "surround" "duplicate" "mark" "increment" "decrement" "append" "prepend"
    "align" "splice" "slurp" "barf" "raise" "split" "zap" "exchange" "fill"
    "tabify" "untabify" "paste" "copy" "cut" "move" "up" "down" "next"
    "previous" "left" "right" "beginning" "end" "select" "expand" "contract"
    "clear" "sort" "reverse" "quote" "just" "self")
  "Words in a command name that suggest it acts at point or on the region.")

(defconst mc--unit-words
  '("word" "words" "line" "lines" "sexp" "paragraph" "defun" "sentence" "char"
    "chars" "symbol" "rectangle" "region" "list")
  "Text units.  Mentioning one suggests the command works around point.")

(defun mc--name-evidence (command)
  (let* ((name (symbol-name command))
         (words (split-string name "[-/:]+" t))
         (first (car words))
         (once 0) (once-word nil) (cursor nil) (evidence nil))
    (dolist (group mc--once-words)
      (dolist (word words)
        (when (and (member word (cdr group))
                   (> (car group) once)
                   ;; open-line and open-rectangle are ordinary edits
                   (not (and (equal word "open")
                             (or (member "line" words)
                                 (member "rectangle" words)))))
          (setq once (car group) once-word word))))
    ;; "list" first means a listing; elsewhere it is a unit of structure
    (when (and (equal first "list") (< once 2))
      (setq once 2 once-word "list"))
    ;; next-error and previous-error visit other places
    (when (and (member "error" words) (or (member "next" words)
                                          (member "previous" words)))
      (setq once 3 once-word "error"))
    (setq cursor (cl-find-if (lambda (w) (member w mc--cursor-words)) words))
    (when (> once 0)
      (push (list (- once) (format "name mentions \"%s\"" once-word)) evidence))
    (when cursor
      (push (list 2 (format "name mentions \"%s\"" cursor)) evidence))
    (when (and (zerop once)
               (cl-some (lambda (w) (member w mc--unit-words)) words))
      (push (list 1 "name mentions a unit of text") evidence))
    (when (string-suffix-p "-mode" name)
      (push (list -5 "name ends in -mode") evidence))
    (nreverse evidence)))

(defun mc--symbols-in (form)
  "Return the symbols mentioned anywhere in FORM, including byte code."
  (let ((seen (make-hash-table :test 'eq))
        symbols)
    (cl-labels ((walk (x depth)
                  (when (< depth 200)
                    (cond
                     ((symbolp x)
                      (unless (gethash x seen)
                        (puthash x t seen)
                        (push x symbols)))
                     ((consp x)
                      (while (consp x)
                        (walk (car x) (1+ depth))
                        (setq x (cdr x)))
                      (when x (walk x depth)))
                     ((byte-code-function-p x) (walk (aref x 2) (1+ depth)))
                     ((vectorp x)
                      (mapc (lambda (y) (walk y (1+ depth))) x))))))
      (walk form 0))
    symbols))

(defun mc--interactive-evidence (command)
  (let ((spec (cadr (interactive-form command)))
        evidence)
    (cl-flet ((note (weight reason) (push (list weight reason) evidence)))
      (cond
       ((stringp spec)
        (when (string-match "\\`[*@^]+" spec)
          (let ((flags (match-string 0 spec)))
            (setq spec (substring spec (match-end 0)))
            (when (string-match-p "\\*" flags)
              (note 2 "interactive spec: needs a writable buffer"))
            (when (string-match-p "\\^" flags)
              (note 2 "interactive spec: shift-selection motion"))))
        (let (worst reason)
          (dolist (line (split-string spec "\n" t))
            (pcase (aref line 0)
              (?r (note 1.5 "interactive spec: takes the region"))
              ((or ?f ?F ?D ?G)
               (setq worst -3 reason "interactive spec: reads a file name"))
              ((or ?b ?B)
               (setq worst -3 reason "interactive spec: reads a buffer name"))
              ((or ?a ?C ?v)
               (setq worst -3 reason "interactive spec: reads a function, command or variable"))
              (?e (setq worst -4 reason "interactive spec: handles a mouse event"))
              ((or ?k ?K)
               (setq worst -3 reason "interactive spec: reads a key sequence"))
              ((or ?z ?Z)
               (setq worst -2 reason "interactive spec: reads a coding system"))))
          (when worst (note worst reason))))
       (spec
        (let ((symbols (mc--symbols-in spec)))
          (cl-flet ((uses (&rest fns)
                      (cl-some (lambda (f) (memq f symbols)) fns)))
            (when (uses 'barf-if-buffer-read-only)
              (note 2 "interactive form: needs a writable buffer"))
            (when (uses 'region-beginning 'region-end 'use-region-p 'region-active-p)
              (note 1.5 "interactive form: looks at the region"))
            (when (uses 'handle-shift-selection)
              (note 2 "interactive form: shift-selection motion"))
            (when (uses 'read-file-name 'read-directory-name)
              (note -3 "interactive form: reads a file name"))
            (when (uses 'read-buffer 'read-buffer-to-switch)
              (note -3 "interactive form: reads a buffer name"))
            (when (uses 'read-command 'read-variable 'find-function-read)
              (note -2 "interactive form: reads a command or variable"))))))
      (nreverse evidence))))

(defun mc--property-evidence (command)
  (let (evidence)
    (when (get command 'scroll-command)
      (push '(-4 "marked as a scroll command") evidence))
    (when (get command 'delete-selection)
      (push '(2 "cooperates with delete-selection-mode") evidence))
    (when (eq (get command 'CUA) 'move)
      (push '(2 "marked as a CUA motion command") evidence))
    (when (memq command minor-mode-list)
      (push '(-5 "is a minor mode") evidence))
    evidence))

(defconst mc--global-functions
  '( find-file find-file-noselect find-file-other-window switch-to-buffer
     switch-to-buffer-other-window pop-to-buffer pop-to-buffer-same-window
     display-buffer delete-window delete-other-windows split-window
     split-window-below split-window-right select-window other-window
     make-frame select-frame kill-buffer save-buffer save-some-buffers
     write-region write-file rename-file delete-file copy-file read-file-name
     read-buffer read-directory-name compile compilation-start start-process
     make-process browse-url load-theme enable-theme load load-file kill-emacs
     revert-buffer quit-window help-setup-xref describe-function
     describe-variable customize-variable execute-kbd-macro
     text-scale-increase text-scale-set set-frame-parameter set-face-attribute
     recenter scroll-up scroll-down set-window-start erase-buffer)
  "Calling one of these suggests a command acts beyond the cursor.")

(defconst mc--editing-functions
  '( insert insert-and-inherit insert-before-markers delete-region delete-char
     delete-forward-char delete-backward-char backward-delete-char replace-match
     kill-region kill-line kill-word upcase-region downcase-region
     capitalize-region upcase-word downcase-word capitalize-word
     indent-according-to-mode indent-for-tab-command indent-to
     delete-horizontal-space just-one-space newline newline-and-indent yank
     transpose-subr comment-region uncomment-region self-insert-command
     delete-and-extract-region insert-char open-line join-line
     delete-indentation subst-char-in-region kill-new kill-ring-save
     copy-region-as-kill)
  "Calling one of these suggests a command edits or copies text.")

(defconst mc--motion-functions
  '( forward-char backward-char forward-word backward-word forward-line
     forward-sexp backward-sexp forward-list backward-list up-list down-list
     beginning-of-line end-of-line beginning-of-defun end-of-defun
     forward-paragraph backward-paragraph skip-chars-forward
     skip-chars-backward skip-syntax-forward skip-syntax-backward
     back-to-indentation move-beginning-of-line move-end-of-line goto-char
     re-search-forward re-search-backward search-forward search-backward
     forward-sentence backward-sentence move-to-column push-mark scan-sexps)
  "Calling one of these suggests a command moves around point.")

(defun mc--cursor-function-p (symbol)
  "Non-nil if SYMBOL manages multiple cursors."
  (string-match-p
   "\\`mc/\\(execute-command-for\\|create-fake\\|for-each\\|mark-\\|edit-\\|add-\\|remove-fake\\|unmark-\\|skip-to\\)"
   (symbol-name symbol)))

(defun mc--source-of (command)
  "Read the source form defining COMMAND, or nil if it cannot be found."
  (let* ((file (symbol-file command 'defun))
         (base (and file (concat (file-name-sans-extension file) ".el")))
         (source (cond ((not base) nil)
                       ((file-readable-p base) base)
                       ((file-readable-p (concat base ".gz"))
                        (concat base ".gz")))))
    (when source
      (with-temp-buffer
        (let ((inhibit-message t)
              (message-log-max nil))
          (insert-file-contents source))
        (goto-char (point-min))
        (with-syntax-table emacs-lisp-mode-syntax-table
          (when (re-search-forward
                 (format "^(\\(?:cl-\\)?def[a-z-]*[ \t\n]+%s\\_>"
                         (regexp-quote (symbol-name command)))
                 nil t)
            (goto-char (match-beginning 0))
            (read (current-buffer))))))))

(defun mc--called-functions (command)
  "Return the symbols the definition of COMMAND refers to."
  (let ((def (indirect-function command)))
    (cond
     ((byte-code-function-p def)
      ;; Common primitives are opcodes, so look at both the constants and
      ;; the disassembly.
      (append
       (mc--symbols-in (aref def 2))
       (with-temp-buffer
         (let ((inhibit-message t)
               (message-log-max nil)
               (ops nil))
           (disassemble def (current-buffer))
           (goto-char (point-min))
           (while (re-search-forward
                   "^[0-9]+\\(?::[0-9]+\\)?[ \t]+\\([a-z][a-z-]*\\)" nil t)
             (push (intern-soft (match-string 1)) ops))
           (delq nil ops)))))
     ((subrp def)
      ;; Native-compiled Lisp keeps no byte code; read the source instead.
      (let ((form (mc--source-of command)))
        (if form
            (mc--symbols-in (cl-remove-if #'stringp (nthcdr 3 form)))
          nil)))
     ((consp def) (mc--symbols-in def))
     ;; Lexical closures and interpreted functions in newer Emacs
     ((and (fboundp 'interpreted-function-p)
           (funcall 'interpreted-function-p def))
      (mc--symbols-in (aref def 1))))))

(defun mc--definition-evidence (command)
  (let* ((symbols (mc--called-functions command))
         (prefix (car (split-string (symbol-name command) "[-/]")))
         evidence)
    ;; One level into helpers from the same family, e.g. paredit-*
    (dolist (helper symbols)
      (when (and (not (eq helper command))
                 (fboundp helper)
                 (not (subrp (symbol-function helper)))
                 (not (autoloadp (symbol-function helper)))
                 (not (macrop helper))
                 (not (memq helper mc--editing-functions))
                 (string-prefix-p (concat prefix "-") (symbol-name helper)))
        (setq symbols (append symbols
                              (ignore-errors (mc--called-functions helper))))))
    (cl-flet ((note (weight reason) (push (list weight reason) evidence))
              (first-of (table) (cl-find-if (lambda (f) (memq f table)) symbols)))
      (let ((cursor-fn (cl-find-if #'mc--cursor-function-p symbols))
            (global (first-of mc--global-functions))
            (edit (first-of mc--editing-functions))
            (motion (first-of mc--motion-functions)))
        (when cursor-fn
          (note -100 (format "calls %s, which already handles cursors" cursor-fn)))
        (when global
          (note -3 (format "calls %s" global)))
        (cond (edit (note 2 (format "calls %s" edit)))
              (motion (note 1 (format "calls %s" motion))))
        (when (and edit (memq 'point-min symbols) (memq 'point-max symbols))
          (note -2 "works from point-min to point-max"))
        (when (and (memq 'message symbols) (not edit) (not motion) (not global))
          (note -1 "mainly prints a message"))))
    (nreverse evidence)))

(defvar mc--static-evidence-cache (make-hash-table :test 'eq)
  "Maps a command to (FUNCTION . EVIDENCE).")

(defun mc--static-evidence (command)
  (let* ((def (symbol-function command))
         (cached (gethash command mc--static-evidence-cache)))
    (if (and cached (eq (car cached) def))
        (cdr cached)
      (let ((evidence
             (append
              (cond
               ((string-match-p "\\`\\(mc/\\|mc--\\|rrm/\\)" (symbol-name command))
                '((-100 "is a multiple-cursors command")))
               ((string-match-p "\\(\\`\\|[-/]\\)\\(undo\\|redo\\)\\([-/]\\|\\'\\)"
                                (symbol-name command))
                '((-100 "is undo or redo")))
               (t nil))
              (mc--name-evidence command)
              (ignore-errors (mc--interactive-evidence command))
              (mc--property-evidence command)
              (ignore-errors (mc--definition-evidence command)))))
        (puthash command (cons def evidence) mc--static-evidence-cache)
        evidence))))

;;; Deciding

(defun mc/heuristic-judge (command &optional m-x)
  "Score COMMAND, which has just run for the real cursor.
Return a plist with :command, :verdict (`all', `once' or `weak'),
:score and :evidence.  M-X is as in `mc--observed-evidence'."
  (let* ((evidence (append (mc--observed-evidence m-x)
                           (mc--static-evidence command)))
         (veto (cl-find-if (lambda (e) (<= (car e) -100)) evidence))
         (score (if veto
                    (car veto)
                  (apply #'+ 0.0 (mapcar #'car evidence))))
         (verdict (cond (veto 'once)
                        ((>= score mc/heuristic-confidence-threshold) 'all)
                        ((<= score (- mc/heuristic-confidence-threshold)) 'once)
                        (t 'weak))))
    (list :command command :verdict verdict :score score
          :evidence (if veto (list veto) evidence))))

(defun mc--decision-string (decision)
  (format "%s: %s (score %+.1f: %s)"
          (plist-get decision :command)
          (pcase (plist-get decision :verdict)
            ('all "all cursors")
            ('once "once")
            (_ "unsure"))
          (plist-get decision :score)
          (mapconcat (lambda (e) (format "%+g %s" (nth 0 e) (nth 1 e)))
                     (plist-get decision :evidence)
                     "; ")))

(defun mc/explain-last-command ()
  "Show why the heuristic treated the last unknown command as it did."
  (interactive)
  (message "%s" (if mc--last-decision
                    (mc--decision-string mc--last-decision)
                  "[mc] the heuristic has not judged any command yet")))

(provide 'mc-heuristics)
;;; mc-heuristics.el ends here
