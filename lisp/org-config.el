;; -*- lexical-binding: t; -*-
(defun ns/org-font-setup ()
  ;; Replace list hyphen with dot
  (font-lock-add-keywords 'org-mode
                          '(("^ *\\([-]\\) "
                             (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font "Hack" :weight 'regular :height (cdr face)))
  )

(defun ns/org-mode-setup ()
  (org-indent-mode)
  (flyspell-mode)
  (visual-line-mode 1))

(use-package org
  :ensure nil ; Built-in to emacs, do not install.
  :commands (org-capture org-agenda)
  :hook
  (org-mode . ns/org-mode-setup)
  :custom
  (org-M-RET-may-split-line '((default . nil)))
  (org-insert-heading-respect-content t)
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-directory "~/ark/org")
  :config
  (setq org-ellipsis " ▾"
        org-hide-emphasis-markers t
        org-src-fontify-natively t
        org-fontify-quote-and-verse-blocks t
        org-hide-block-startup nil
        org-startup-folded 'content
        org-cycle-separator-lines 2
        org-capture-bookmark nil)

  (setq org-modules
        '(org-habit))

  ;; Resize latex figures
  (setq org-format-latex-options
        (plist-put org-format-latex-options :scale 1.5))

  (setq org-habit-graph-column 60)

  ;; Save Org buffers after refiling!
  (advice-add 'org-refile :after 'org-save-all-org-buffers)

  (ns/org-font-setup))

  (use-package org-super-agenda
    :after org-agenda
    :config
    ;; Empty keymap prevents super agenda from inheriting original Emacs bindings.
    (setq org-super-agenda-header-map (make-sparse-keymap))
    (org-super-agenda-mode)
    :custom-face
    (org-super-agenda-header
     ((t (:foreground
          "#2fafef"
          ;; "#89b4fa"
                      ;:background "#313244"
                      :weight bold
                      :height 1.0))))
    )

;; Open the agenda file as the only window
  (setq org-agenda-window-setup 'only-window)
  (setq org-agenda-files
        '("~/ark/org/agenda/inbox.org"
          "~/ark/org/agenda/projects.org"
          "~/ark/org/agenda/cron.org"))

  (setq org-agenda-span 'day
        org-agenda-start-with-log-mode t
        org-agenda-window-setup 'current-window)

  (setq org-todo-keywords
        '((sequence "TODO(t)" "NEXT(n)" "WAIT(w@)" "|" "DONE(d!)" "CANC(c)")))

  ;; Check colors with `list-colors-display'
  (setq org-todo-keyword-faces
        '(("NEXT" . (:foreground "coral" :weight bold))
          ("GOAL" . (:foreground "orange red" :weight bold))
          ("WAIT" . (:foreground "HotPink2" :weight bold))))

  (defun ns/org-archive-targets()
    "Expand the contents of the archive dir."
    (directory-files (expand-file-name "agenda/archive" org-directory) t ".org"))

  (setq org-refile-targets
        '(("~/ark/org/agenda/projects.org" :maxlevel . 3)
          (ns/org-archive-targets :maxlevel . 1))
        org-refile-use-outline-path 'file
        org-outline-path-complete-in-steps nil)

  ;; Put mutually exclusive tags inside the group blocks.
  (setq org-tag-alist
        '((:startgroup)
          ("Areas")
          (:grouptags)
          ("@home" . ?H)
          ("@work" . ?W)
          (:endgroup)

          (:startgroup)
          ("Contexts")
          (:grouptags)
          ("@computer" . ?C)
          ("@mobile" . ?M)
          ("@calls" . ?A)
          ("@errands" . ?E)
          (:endgroup)

          ;; Task Types
          (:startgrouptag . nil)
          ("Types")
          (:grouptags)
          ("@easy" . ?x)
          ("@hacking" . ?h)
          ("@writing" . ?w)
          ("@creative" . ?v)
          ("@finance" . ?a)
          ("@email" . ?e)
          ("@medical" . ?m)
          ("@system" . ?s)
          (:endgrouptag)

          ;; Workflow states
          (:startgroup . nil)
          ("States")
          (:grouptags)
          ("@plan" . ?p)
          ("@review" . ?r)
          ("@followup" . ?f)
          (:endgroup)))

  (setq org-use-tag-inheritance "^@")

    ;;; ----- Time Tracking -----
  ;; Clock in on the current task when setting a timer
  (add-hook 'org-timer-set-hook #'org-clock-in)
  ;; Clock out of the current task when the timer is complete
  (add-hook 'org-timer-done-hook #'org-clock-out)

(defun ns/agenda-project (item)
  "Return the top-level project name for agenda ITEM."
  (org-super-agenda--when-with-marker-buffer (org-super-agenda--get-marker item)
    (car (org-get-outline-path t))))

(defun ns/agenda-skip-unless-task (state)
  "Skip the entry unless it has a keyword and its level-2 task is in STATE."
  (unless (and (org-get-todo-state)
               (save-excursion
                 (while (and (> (org-current-level) 2)
                             (org-up-heading-safe)))
                 (equal (org-get-todo-state) state)))
    ;; Return the position to resume searching from
    (save-excursion (outline-next-heading) (point))))

(defun ns/agenda-task-block (state header)
  "Agenda block of tasks in STATE, with all their subtasks, under HEADER."
  `(tags "LEVEL>1"
         ((org-agenda-overriding-header ,header)
          (org-agenda-skip-function '(ns/agenda-skip-unless-task ,state))
          (org-tags-match-list-sublevels t)
          (org-agenda-prefix-format "%l%l")
          (org-agenda-sorting-strategy '(category-keep))
          (org-super-agenda-groups '((:auto-map ns/agenda-project))))))

  ;; Configure custom agenda views
  ;; More on agenda view commands at `https://emacsdocs.org/docs/org/Agenda-Commands'
  ;; Tip: run `describe-mode' (C-h m) to bring up commands to run while in the agenda.
  (setq org-agenda-custom-commands
        `(("d" "Dashboard"
           ((agenda ""
                    ((org-agenda-span 7)
                     (org-agenda-start-on-weekday nil)
                     (org-deadline-warning-days 0)
                     (org-scheduled-past-days 0)
                     (org-agenda-day-face-function (lambda (date) 'org-agenda-date))
                     (org-agenda-format-date "%A %-e %B %Y")
                     (org-agenda-skip-function '(org-agenda-skip-entry-if 'todo 'done))))
            (tags-todo "LEVEL=2+TODO=\"NEXT\"|CATEGORY=\"inbox\"+TODO=\"NEXT\""
                       ((org-agenda-overriding-header "Next Actions")
                        (org-agenda-prefix-format "  %:c ")
                        (org-agenda-sorting-strategy '(category-keep))
                        (org-super-agenda-groups
                         '((:name none :category "inbox" :order 0)
                           (:auto-parent t :order 1)))))
            (tags-todo "LEVEL=2+TODO=\"WAIT\"|CATEGORY=\"inbox\"+TODO=\"WAIT\""
                       ((org-agenda-overriding-header "Waiting On")
                        (org-agenda-prefix-format "  %:c ")
                        (org-agenda-sorting-strategy '(category-keep))
                        (org-super-agenda-groups
                         '((:name none :category "inbox" :order 0)
                           (:auto-parent t :order 1)))))
            (alltodo ""
                     ((org-agenda-overriding-header "Inbox")
                      (org-super-agenda-groups nil)
                      (org-agenda-files '("~/ark/org/agenda/inbox.org"))))
            (agenda "" ((org-agenda-span 14)
                        (org-agenda-start-day "+7d")
                        (org-agenda-start-on-weekday nil)
                        (org-deadline-warning-days 0)
                        (org-agenda-block-separator nil)
                        (org-agenda-format-date "%A %-e %B %Y")
                        (org-agenda-entry-types '(:deadline :scheduled))
                        (org-agenda-day-face-function (lambda (date) 'org-agenda-date))
                        (org-agenda-overriding-header "Upcoming Deadlines (+14d)")))))
          ("p" "Projects"
           ((agenda ""
                    ((org-agenda-span 7)
                     (org-deadline-warning-days 0)
                     (org-scheduled-past-days 0)
                     (org-agenda-day-face-function (lambda (date) 'org-agenda-date))
                     (org-agenda-format-date "%A %-e %B %Y")
                     (org-agenda-skip-function '(org-agenda-skip-entry-if 'todo 'done))))
            ,(ns/agenda-task-block "NEXT" "Next Actions")
            ,(ns/agenda-task-block "WAIT" "Waiting On")
            ,(ns/agenda-task-block "TODO" "Project Backlog")
            (agenda "" ((org-agenda-span 14)
                        (org-agenda-start-day "+7d")
                        (org-agenda-start-on-weekday nil)
                        (org-deadline-warning-days 0)
                        (org-agenda-block-separator nil)
                        (org-agenda-format-date "%A %-e %B %Y")
                        (org-agenda-entry-types '(:deadline :scheduled))
                        (org-agenda-day-face-function (lambda (date) 'org-agenda-date))
                        (org-agenda-overriding-header "Upcoming Deadlines (+14d)"))))
           ((org-agenda-files '("~/ark/org/agenda/projects.org"))))

          ))

  (defun ns/org-goto-level (level prompt)
    "Pick an unfinished heading at LEVEL in this buffer and go to it."
    (let ((org-refile-targets `((nil :level . ,level)))
          (org-refile-use-outline-path t)
          (org-outline-path-complete-in-steps nil)
          (org-refile-target-verify-function
           (lambda () (not (org-entry-is-done-p)))))
      (goto-char (nth 3 (org-refile-get-location prompt)))))

  (setq org-capture-templates
        (let* ((props (concat ":PROPERTIES:\n"
                              ":CAPTURED: %U\n"
                              ":ID: %(org-id-new)\n"))
               (without-time (concat props ":END:\n\n%a\n%?"))
               (with-time (concat "DEADLINE: %^T\n" props
                                  ":APPT_WARNTIME: 20\n:END:\n\n%a\n%?")))
          `(("t" "Tasks")
            ("tt" "Task to do" entry (file+headline "agenda/inbox.org" "Tasks")
             ,(concat "* TODO %^{Title} %^g\n" without-time))
            ("td" "Task with deadline" entry (file+headline "agenda/inbox.org" "Tasks")
             ,(concat "* TODO %^{Title} %^g\n" with-time))
            ("tr" "Recurring task" entry (file+headline "agenda/cron.org" "Recurring")
             ,(concat "* TODO %^{Title}\n"
                      "SCHEDULED: <%(org-read-date nil nil nil \"First date\") %^{Repeat|+1w|+1d|+1m|+1y}>\n"
                      without-time))

            ("p" "Projects")
            ("pn" "New project" entry (file "agenda/projects.org")
             ,(concat "* %^{Project} [/]\n" without-time) :empty-lines 1)
            ("pt" "Project task" entry
             (file+function "agenda/projects.org" (lambda () (ns/org-goto-level 1 "Project")))
             ,(concat "* TODO %^{Task} [/]\n" without-time))
            ("ps" "Project subtask" entry
             (file+function "agenda/projects.org" (lambda () (ns/org-goto-level 2 "Task"))
                            ,(concat "* TODO %^{Subtask}\n" without-time))))))

(use-package org-bullets
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("◉" "○" "●" "○" "●" "○" "●")))

(defun ns/org-mode-visual-fill ()
  (setq visual-fill-column-width 100
        visual-fill-column-center-text t)
  (visual-fill-column-mode 1))

(use-package visual-fill-column
  :hook (org-mode . ns/org-mode-visual-fill))

(use-package org-appear
   :hook (org-mode . org-appear-mode))

(use-package evil-org
  :after org
  :hook (org-mode . (lambda () evil-org-mode))
  :config
  (require 'evil-org-agenda)
  (evil-org-set-key-theme '(navigation todo insert textobjects additional))
  (evil-org-agenda-set-keys))

(ns/leader-spc 'override
  "o"   '(:ignore t :wk "org mode")

  "oi"  '(:ignore t :wk "insert")
  "oil" '(org-insert-link :wk "insert link")

  "oo"  '(org-agenda :wk "open agenda")

  "on"  '(org-toggle-narrow-to-subtree :wk "toggle narrow")
  "os"  '(consult-org-roam-search :wk "search notes")
  ;; "oa"  '(org-agenda :wk "status")
  "ot"  '(org-todo-list :wk "todos")
  "oc"  '(org-capture t :wk "capture")
  "ox"  '(org-export-dispatch t :wk "export"))

(defun ns/open-custom-agenda ()
  "Open the custom agenda view."
  (interactive)
  (org-agenda nil "d"))

(general-def 'override
  :prefix "C-c"
  "a" '(org-agenda :wk "org agenda")
  "c" '(org-capture :wk "org capture")
  "d" '(ns/open-custom-agenda :wk "main agenda dashboard")
  )

(with-eval-after-load 'org
  (org-babel-do-load-languages
      'org-babel-load-languages
      '(
        (emacs-lisp . t)
        (python . t)
        (shell . t)
        (C . t)
        (dot . t)
       ))
  (push '("conf-unix" . conf-unix) org-src-lang-modes))
;; Disable execution confirmations
(setq org-confirm-babel-evaluate nil)

(use-package org-tempo
  :ensure nil
  :after org
  :config
  (let ((templates '(("sh"  . "src sh")
                     ("el"  . "src emacs-lisp")
                     ("ini" . "src emacs-lisp :tangle \"init.el\" :mkdirp yes")
                     ("vim" . "src vim")
                     ("py"  . "src python")
                     ("rs"  . "src rust")
                     ("cs"  . "src csharp")
                     ("sql"  . "src sql")
                     ("y"  . "src yaml")
                     ;; Leetcode snippet
                     ("leet" .
                      "src C++ :includes <iostream> :flags -I./src/util -std=c++20 :tangle src/ .cpp")

                     ("cpp" . "src C++ :includes <iostream>"))))
    (dolist (template templates)
      (push template org-structure-template-alist))))

(use-package org-journal
  :custom
  (org-journal-dir "~/ark/org/journal/")
  (org-journal-file-format "%Y-%m-%d"))

(ns/leader-spc 'override
  "oj"  '(:ignore t :wk "org journal")
  "ojn" '(org-journal-new-entry :wk "new journal entry")
  "ojs" '(org-journal-search-forever :wk "search journal"))

(use-package org-drill)
