;; -*- lexical-binding: t; -*-

(require 'multiple-cursors-core)

(defvar heur-runs 0
  "How many times a command defined below has run.")

(defvar heur-commands
  `((heur-stamp . ,(lambda () (insert "!")))
    (heur-peek . ,(lambda () (display-buffer (get-buffer-create "*heur-peek*"))))
    (heur-hm . ,(lambda ()))
    (heur-log . ,(lambda ()
                   (with-current-buffer (get-buffer-create "*heur-log*")
                     (insert "entry\n"))))
    (heur-flip . ,(lambda () (reverse-region (point-min) (point-max))))
    (heur-stamp-or-quit . ,(lambda ()
                             (if (looking-at "x2")
                                 (signal 'quit nil)
                               (insert "!"))))))

;; Commands are defined as the features ask for them, always afresh.
(Given "^C-! runs the command \"\\(.+\\)\"$"
       (lambda (name)
         (let* ((symbol (intern name))
                (body (cdr (assq symbol heur-commands))))
           (fset symbol (lambda () (interactive)
                          (setq heur-runs (1+ heur-runs))
                          (funcall body)))
           (global-set-key (kbd "C-!") symbol))))

(Given "^the heuristic uses its default settings$"
       (lambda ()
         (setq mc/heuristic-confidence-threshold 2.0
               mc/weak-heuristic-action 'once)))

(Given "^\"\\(.+\\)\" is listed to run once$"
       (lambda (name)
         (add-to-list 'mc/cmds-to-run-once (intern name))))

(Given "^weak heuristic scores run for all cursors$"
       (lambda () (setq mc/weak-heuristic-action 'all)))

(Given "^multiple-cursors always runs unknown commands once$"
       (lambda () (setq mc/always-run-once t)))

(Given "^the mark ring holds nothing new$"
       (lambda ()
         (setq mark-ring nil)
         (set-marker (mark-marker) (point))))

(When "^I reset the run counter$"
      (lambda () (setq heur-runs 0)))

(Then "^the command should have run \\([0-9]+\\) times?$"
      (lambda (num)
        (cl-assert (= (string-to-number num) heur-runs) nil
                   "Expected %s runs, but there were %d." num heur-runs)))

(Given "^I have cursors at \"\\(.+\\)\" on separate lines \"\\(.+\\)\"$"
       (lambda (needle words)
         (insert (mapconcat #'identity (split-string words) "\n") "\n")
         (goto-char (point-min))
         (search-forward needle)
         (set-mark (point))
         (goto-char (match-beginning 0))
         (mc/mark-all-like-this)
         (mc/keyboard-quit)))

(Then "^the lines should read \"\\(.+\\)\"$"
      (lambda (words)
        (let ((actual (split-string (buffer-string))))
          (cl-assert (equal actual (split-string words)) nil
                     "Expected lines %s, but got %s." words actual))))
