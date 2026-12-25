;;; misc.el --- projectile

;; Moved out of init.el unchanged, December 2026. Not loaded unless its line
;; at the end of init.el is uncommented.
;;
;; Review before re-enabling:
;; - The built-in project.el (C-x p) may be enough.
;; - It loads after 5 seconds even if unused. Remove ":defer 5" to load it on
;;   first use of the key.

;; Projectile for projects
(use-package projectile
  :after ivy
  :defer 5
  :bind-keymap*
              ;; AutoHotKey may be set up with the Windows key as super
              (("s-p" . projectile-command-map)
              ("C-c p" . projectile-command-map))
  :custom
  (projectile-completion-system 'ivy)
  :config
  (projectile-mode 1))
