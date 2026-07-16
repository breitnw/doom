;;; modules/visual/splash.el -*- lexical-binding: t; -*-

(defun wizard ()
  (let ((banner '("            ,    _      *"
                  "           /|   | |  *   "
                  "         _/_\\_  >_< *  * "
                  "        .-\\-/.   |       "
                  "       /  | | \\_ |       "
                  "       \\ \\| |\\__(/  doom emacs"
                  "       /(`---')  |       "
                  "      / /     \\  |       "
                  "   _.'  \\'-'  /  |       "
                  "   `----'`=-='   '       "
                  ""
                  )))
    (propertize (string-join banner "\n")
                'face '+dashboard-banner)))

(setq +dashboard-ascii-banner-fn #'wizard)

(setq +dashboard-menu-sections
      '(("Recently opened files" :icon
         (nerd-icons-faicon "nf-fa-file_text" :face '+dashboard-menu-title)
         :action recentf-open-files)
        ("Reload last session" :icon
         (nerd-icons-octicon "nf-oct-history" :face '+dashboard-menu-title)
         :when
         (cond
          ((modulep! :ui workspaces)
           (file-exists-p
            (expand-file-name persp-auto-save-fname persp-save-dir)))
          ((require 'desktop nil t)
           (file-exists-p
            (desktop-full-file-name))))
         :action doom/quickload-session)
        ("Open org-agenda" :icon
         (nerd-icons-faicon "nf-fa-calendar" :face '+dashboard-menu-title)
         :when
         (fboundp 'org-agenda)
         :action org-agenda)
        ("Open project" :icon
         (nerd-icons-faicon "nf-fa-archive" :face '+dashboard-menu-title)
         :action projectile-switch-project)
        ("Jump to bookmark" :icon
         (nerd-icons-octicon "nf-oct-bookmark" :face '+dashboard-menu-title)
         :action bookmark-jump)
        ("Open private configuration" :icon
         (nerd-icons-octicon "nf-oct-tools" :face '+dashboard-menu-title)
         :when
         (file-directory-p doom-user-dir)
         :action doom/open-private-config)
        ("Open documentation" :icon
         (nerd-icons-faicon "nf-fa-book" :face '+dashboard-menu-title)
         :action doom/help)))

(advice-add '+dashboard-widget-footer :override
            (lambda ()
              (+dashboard-insert
               (with-temp-buffer
                 (insert (propertize " " 'display '(space . (:relative-height 2.0))) "\n")
                 (insert-text-button
                  (or (nerd-icons-faicon "nf-fa-github_alt"
                                         :face '+dashboard-footer-icon
                                         :height 1.3
                                         :v-adjust -0.15)
                      (propertize "github" 'face '+dashboard-footer))
                  'action (lambda (_) (browse-url "https://github.com/doomemacs"))
                  'follow-link t
                  'help-echo "Open Doom Emacs github page")
                 (insert "\n")
                 (buffer-string)))))
