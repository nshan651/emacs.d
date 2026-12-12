;; -*- lexical-binding: t; -*-
(use-package xterm-color
  :config
  ;; Enable ANSI escape handling in eshell
  (with-eval-after-load 'eshell
    (add-hook 'eshell-before-prompt-hook
              (lambda ()
                (setq xterm-color-preserve-properties t)))

    (add-to-list 'eshell-preoutput-filter-functions 'xterm-color-filter)
    (setq eshell-output-filter-functions (remove 'eshell-handle-ansi-color eshell-output-filter-functions))
    (setenv "TERM" "xterm-256color"))

  ;; Enable ANSI escape handling in M-x compile
  (setq compilation-environment '("TERM=xterm-256color"))

  (defun ns/advice-compilation-filter (f proc string)
    (funcall f proc (xterm-color-filter string)))

  (advice-add 'compilation-filter :around #'ns/advice-compilation-filter))

(use-package eat
  :bind (("C-c e" . eat))
  :custom
  (eat-term-name "xterm-256color")
  (explicit-shell-file-name (executable-find "zsh"))
  (shell-file-name (executable-find "zsh"))
  :config
  (add-hook 'eshell-load-hook #'eat-eshell-mode))

;; eat conflicts with evil keybinds.
(with-eval-after-load 'eat
  (evil-define-key '(normal insert) eat-mode-map
    (kbd "C-S-v") #'eat-yank)
  (evil-define-key 'insert eat-mode-map
    (kbd "C-y") #'eat-yank)
  (evil-define-key 'normal eat-mode-map
    (kbd "p") #'eat-yank
    (kbd "P") #'eat-yank))

(use-package vterm
  :commands (vterm vterm-other-window)
  :bind (("C-c v" . vterm)
         :map vterm-mode-map
         ("C-q"   . vterm-send-next-key)) ; send the next key straight to the terminal
  :custom
  (vterm-max-scrollback 1000000)
  (vterm-timer-delay 0.02)               ; snappier redraws (default 0.1)
  (vterm-kill-buffer-on-exit t)
  (vterm-clear-scrollback-when-clearing t)
  :hook
  (vterm-mode . (lambda ()
                  (setq-local global-hl-line-mode nil)
                  (display-line-numbers-mode -1)))
  :config
  (with-eval-after-load 'evil
    (evil-set-initial-state 'vterm-mode 'insert)
    (evil-define-key '(normal insert) vterm-mode-map
      (kbd "C-S-v") #'vterm-yank)
    (evil-define-key 'normal vterm-mode-map
      (kbd "p") #'vterm-yank
      (kbd "P") #'vterm-yank)))
