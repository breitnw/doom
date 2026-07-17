;;; modules/app/mail.el -*- lexical-binding: t; -*-

;; Any mail functionality relating to the remote server is configured by Nix.
;; This file only holds config related to the client appearance and behaviors

(after! mu4e
  ;; don't colorize messages, it reduces readability
  (setq shr-color-visible-luminance-min 60
        shr-color-visible-distance-min 5
        shr-use-colors nil)
  (advice-add #'shr-colorize-region :around (defun shr-no-colourise-region (&rest _)))

  (custom-set-faces!
    `(mu4e-forwarded-face :inherit outline-1)
    `(mu4e-replied-face   :inherit outline-1)
    `(mu4e-highlight-face :inherit 'nerd-icons-blue))

  (map! :map mu4e-main-mode-map
        :mnv "o" #'mu4e-search-maildir)

  (setq mu4e-headers-thread-blank-prefix '("  " . "  ")
        mu4e-headers-thread-child-prefix '("├─" . "├─")
        mu4e-headers-thread-connection-prefix '("│ " . "│ ")
        mu4e-headers-thread-duplicate-prefix '("= " . "= ")
        mu4e-headers-thread-first-child-prefix '("├─" . "├─")
        mu4e-headers-thread-last-child-prefix '("└─" . "└─")
        mu4e-headers-thread-orphan-prefix '("┬─" . "┬─")
        mu4e-headers-thread-root-prefix '("□ " . "□ ")
        mu4e-headers-thread-single-orphan-prefix '("── " . "── "))

  ;; hide addresses on the main page to conserve space
  (setq mu4e-main-hide-personal-addresses t)

  ;; don't hard wrap lines when composing messages
  (setq mu4e-compose-format-flowed t)

  ;; every new email composition gets its own frame!
  (setq mu4e-compose-switch t)

  (setq message-kill-buffer-on-exit t)
  (setq mu4e-attachment-dir "~/Downloads"))

;; (use-package! mu4e-sidebar
;;   :after mu4e evil)
