;;; web.el --- HTML, CSS, REST, jq and YAML

;; Moved out of init.el unchanged, December 2026. Not loaded unless its line
;; at the end of init.el is uncommented.
;;
;; Review before re-enabling:
;; - The emmet hooks never worked: use-package adds "-hook" itself, so
;;   sgml-mode-hook becomes sgml-mode-hook-hook. Use sgml-mode and css-mode.
;; - cesco/django calls projectile, which is in modules/misc.el.
;; - jq-mode loads at startup. Add ":defer t".
;; - yaml-mode sets up its own file types, so its :mode line is not needed.

;; JQ mode for json. Installed for use with restclient
(use-package jq-mode)

;; REST-client
(use-package restclient
  :mode ("\\.http\\'" . restclient-mode))

;; emmet-mode for amazing html and css
(use-package emmet-mode
  :hook
  ((sgml-mode-hook . emmet-mode)
   (css-mode-hook . emmet-mode)))

(use-package web-mode
  :mode ("\\.html$" . web-mode)
  :preface
  ;; H/T https://emacs.stackexchange.com/a/32659/28438
  (defun cesco/django ()
    (if (projectile-project-p)
        (if (file-exists-p (concat (projectile-project-root) "manage.py"))
            (web-mode-set-engine "django"))))
  :hook (web-mode . cesco/django))

(use-package yaml-mode
  :mode ("\\.yml$" . yaml-mode))
