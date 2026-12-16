;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; [[file:config.org::*Font][Font:1]]
;; (setq doom-font (font-spec :family "AporeticSansMonoNerdFont" :size 13.0))
(setq doom-font (font-spec :family "JetBrainsMono Nerd Font" :size 13.0))
;; (setq doom-font (font-spec :family "Terminess Nerd Font" :size 13.0))
;; Font:1 ends here

;; [[file:config.org::*Theme][Theme:1]]
(setq doom-theme 'doom-tomorrow-night)
;; Theme:1 ends here

;; [[file:config.org::*Frame transparency][Frame transparency:1]]
(add-to-list 'default-frame-alist '(alpha-background . 90))
;; Frame transparency:1 ends here

;; [[file:config.org::*Line numbers][Line numbers:1]]
(setq display-line-numbers-type 'relative)
;; Line numbers:1 ends here

;; [[file:config.org::*Modeline][Modeline:1]]
(setq display-time-format "%H:%M"
      display-time-24hr-format t
      display-time-default-load-average nil)
(display-time-mode 1)
(display-battery-mode 1)

(after! doom-modeline
  (setq doom-modeline-time-icon nil))
;; Modeline:1 ends here

;; [[file:config.org::*Editing][Editing:1]]
(setq-default tab-width 4)
;; Editing:1 ends here

;; [[file:config.org::*Scroll margin][Scroll margin:1]]
(setq-default scroll-margin 7)
(add-hook! '(Info-mode-hook term-mode-hook eshell-mode-hook shell-mode-hook
             erc-mode-hook vterm-mode-hook comint-mode-hook)
  (setq-local scroll-margin 0))
;; Scroll margin:1 ends here

;; [[file:config.org::*Visual line movement][Visual line movement:1]]
(after! evil
  (evil-define-motion +my/evil-next-line (count)
    "Move down one visual line, or COUNT real lines."
    (if count (evil-next-line count) (evil-next-visual-line)))

  (evil-define-motion +my/evil-previous-line (count)
    "Move up one visual line, or COUNT real lines."
    (if count (evil-previous-line count) (evil-previous-visual-line))))

(map! :nv "j" #'+my/evil-next-line
      :nv "k" #'+my/evil-previous-line)
;; Visual line movement:1 ends here

;; [[file:config.org::*General][General:1]]
(setq org-directory "~/Documents/Nextcloud/org/"
      org-agenda-files (list (expand-file-name "agenda/" org-directory)))

(after! org
  (setq org-hide-emphasis-markers t
        org-startup-with-inline-images t
        org-src-content-indentation 0
        org-M-RET-may-split-line '((default . nil))
        org-insert-heading-respect-content t
        org-log-done 'time
        org-log-into-drawer t
        org-deadline-warning-days 0
        org-confirm-babel-evaluate nil)
  ;; <s TAB style block templates
  (require 'org-tempo))

(add-hook! 'org-mode-hook #'visual-line-mode #'visual-wrap-prefix-mode)
;; General:1 ends here

;; [[file:config.org::*Typography][Typography:1]]
(custom-set-faces!
  '(org-document-title :family "Iosevka Aile" :weight bold :height 1.3)
  '(org-level-1 :inherit outline-1 :family "Iosevka Aile" :weight bold :height 1.3)
  '(org-level-2 :inherit outline-2 :family "Iosevka Aile" :weight bold :height 1.2)
  '(org-level-3 :inherit outline-3 :family "Iosevka Aile" :weight bold :height 1.1)
  '(org-level-4 :inherit outline-4 :family "Iosevka Aile" :weight bold)
  '(org-level-5 :inherit outline-5 :family "Iosevka Aile" :weight bold)
  '(org-level-6 :inherit outline-6 :family "Iosevka Aile" :weight bold)
  '(org-level-7 :inherit outline-7 :family "Iosevka Aile" :weight bold)
  '(org-level-8 :inherit outline-8 :family "Iosevka Aile" :weight bold))
;; Typography:1 ends here

;; [[file:config.org::*Body font][Body font:1]]
(setq doom-variable-pitch-font (font-spec :family "Iosevka Aile" :size 13.0))

(add-hook 'org-mode-hook #'mixed-pitch-mode)
(setq +zen-mixed-pitch-modes (remq 'org-mode +zen-mixed-pitch-modes))
;; Body font:1 ends here

;; [[file:config.org::*Body font][Body font:2]]
(after! mixed-pitch
  (setq mixed-pitch-fixed-pitch-faces
        (seq-remove (lambda (face)
                      (or (memq face '(org-todo org-done))
                          (string-prefix-p "org-todo-keyword-"
                                           (symbol-name face))))
                    mixed-pitch-fixed-pitch-faces)))
;; Body font:2 ends here

;; [[file:config.org::*Heading stars][Heading stars:1]]
(after! org
  (setq org-ellipsis " ▾"))

(after! org-modern
  (setq org-modern-star nil))
;; Heading stars:1 ends here

;; [[file:config.org::*Keyboard links][Keyboard links:1]]
(after! org
  (org-link-set-parameters
   "kbd"
   :face 'help-key-binding
   :activate-func
   (lambda (start _end _path bracketp)
     (when (and bracketp org-link-descriptive)
       ;; Hide "kbd:"; Org already hides the surrounding brackets.
       (put-text-property (+ start 2) (+ start 6)
                          'invisible 'org-link)))))
;; Keyboard links:1 ends here

;; [[file:config.org::*Now line and time grid][Now line and time grid:1]]
(after! org-agenda
  (setq org-agenda-current-time-string
        "← now ───────────────────────────────────────────────"
        org-agenda-time-grid
        '((daily today require-timed)
          (800 1000 1200 1400 1600 1800 2000)
          " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄")))
;; Now line and time grid:1 ends here

;; [[file:config.org::*Columns][Columns:1]]
(after! org-agenda
  (setf (alist-get 'agenda org-agenda-prefix-format)
        " %i %-12.12:c %-12t%-12s"))
;; Columns:1 ends here

;; [[file:config.org::*Calendar events][Calendar events:1]]
(defvar +my/org-agenda-calendar-category "calendar"
  "Agenda category of the events samaya-sync writes to calendar.org.")

(defvar +my/org-agenda-hidden-event-titles '("(no title)")
  "Calendar events with one of these titles are left out of the agenda.")

(defun +my/org-agenda--calendar-line-p ()
  "Non-nil if the agenda line at point is a calendar event."
  (equal (get-text-property (point) 'org-category)
         +my/org-agenda-calendar-category))

(defun +my/org-agenda--entry-key ()
  "Return (DAY TIME TITLE) for the dated agenda entry at point, or nil."
  (when-let* ((day (get-text-property (point) 'day))
              (marker (get-text-property (point) 'org-marker))
              ((buffer-live-p (marker-buffer marker))))
    (list day
          (get-text-property (point) 'time-of-day)
          (org-with-point-at marker (org-get-heading t t t t)))))

(defun +my/org-agenda--hide-deadline-label ()
  "Blank out the \"Deadline:\" label on the agenda line at point."
  (when (equal (get-text-property (point) 'type) "deadline")
    (save-excursion
      (when (search-forward (string-trim (car org-agenda-deadline-leaders))
                            (line-end-position) t)
        (put-text-property (match-beginning 0) (match-end 0) 'display
                           (make-string (- (match-end 0) (match-beginning 0))
                                        ?\s))))))

(defun +my/org-agenda-tidy-calendar-h ()
  "Drop duplicate and untitled calendar events and their \"Deadline:\" labels."
  (let ((inhibit-read-only t)
        (seen (make-hash-table :test #'equal)))
    (save-excursion
      ;; Pass 1: remember every entry from your own files.
      (goto-char (point-min))
      (while (not (eobp))
        (unless (+my/org-agenda--calendar-line-p)
          (when-let* ((key (+my/org-agenda--entry-key)))
            (puthash key t seen)))
        (forward-line 1))
      ;; Pass 2: keep the first copy of each titled calendar event.
      (goto-char (point-min))
      (while (not (eobp))
        (let ((key (and (+my/org-agenda--calendar-line-p)
                        (+my/org-agenda--entry-key))))
          (cond ((null key) (forward-line 1))
                ((or (gethash key seen)
                     (member (nth 2 key) +my/org-agenda-hidden-event-titles))
                 (delete-region (line-beginning-position)
                                (min (point-max) (1+ (line-end-position)))))
                (t (puthash key t seen)
                   (+my/org-agenda--hide-deadline-label)
                   (forward-line 1))))))))

(add-hook 'org-agenda-finalize-hook #'+my/org-agenda-tidy-calendar-h)
;; Calendar events:1 ends here

;; [[file:config.org::*Denote][Denote:1]]
(use-package! denote
  ;; `denote-dired' is an alias Denote doesn't autoload.
  :commands denote-dired
  :hook (dired-mode . denote-dired-mode)
  :config
  (setq denote-directory (expand-file-name "~/Documents/Nextcloud/org/notes")
        denote-known-keywords '("emacs" "journal" "minutes" "swe")
        ;; Pick dates with Org's date prompt.
        denote-date-prompt-use-org-read-date t)
  (denote-rename-buffer-mode 1))

(use-package! consult-denote
  :after denote
  :config
  (consult-denote-mode 1))
;; Denote:1 ends here

;; [[file:config.org::*Journal][Journal:1]]
(use-package! denote-journal
  :commands (denote-journal-new-entry
             denote-journal-new-or-existing-entry
             denote-journal-link-or-create-entry)
  :hook (calendar-mode . denote-journal-calendar-mode)
  :config
  (setq denote-journal-directory (expand-file-name "journal" denote-directory)
        denote-journal-keyword "journal"
        denote-journal-interval 'daily
        denote-journal-title-format 'day-date-month-year))
;; Journal:1 ends here

;; [[file:config.org::*Keybindings][Keybindings:1]]
(map! :leader
      (:prefix "n"
       :desc "New note (Denote)"   "n" #'denote
       :desc "Denote dired"        "d" #'denote-dired
       :desc "Grep notes"          "g" #'consult-denote-grep
       :desc "Find note"           "f" #'denote-open-or-create
       :desc "Journal entry"       "j" #'denote-journal-new-or-existing-entry))
;; Keybindings:1 ends here

;; [[file:config.org::*Recompile][Recompile:1]]
(defun +my/recompile-last (&optional edit-command)
  "Re-run the last compilation, whatever buffer you are in.
With a prefix argument EDIT-COMMAND, edit the command before running it."
  (interactive "P")
  (if-let* ((buf (get-buffer "*compilation*")))
      (with-current-buffer buf
        (recompile edit-command))
    ;; Nothing compiled yet: fall back to a normal compile.
    (call-interactively #'compile)))

(map! :leader
      :desc "Recompile last" "c C" #'+my/recompile-last)
;; Recompile:1 ends here

;; [[file:config.org::*Java][Java:1]]
(add-hook! '(java-mode-local-vars-hook java-ts-mode-local-vars-hook)
           :append #'lsp!)
;; Java:1 ends here

;; [[file:config.org::*Remote files (TRAMP)][Remote files (TRAMP):1]]
(setq diff-hl-disable-on-remote t)
;; Remote files (TRAMP):1 ends here
