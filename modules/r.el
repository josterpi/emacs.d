;;; r.el --- ESS, Rmarkdown and the R window rule

;; Moved out of init.el unchanged, December 2026. Not loaded unless its line
;; at the end of init.el is uncommented.
;;
;; Review before re-enabling:
;; - ":init (require 'ess-site)" loads all of ESS at startup and defeats
;;   ":defer 5". Remove both; ESS sets up its own file types.
;; - display-buffer-alist is replaced with setq. Use add-to-list, so that other
;;   rules survive.
;; - The .Rmd file type is already set up by poly-R.
;; - C-c h in Rmarkdown buffers hides hledger's C-c h there.

;;; ESS ***********************************************************************


(use-package ess
  :init (require 'ess-site)
  ;; :mode "\\.R\\'"
  :defer 5
  :bind (:map ess-r-mode-map
              ("C-|" . pipe_R_operator)
         :map inferior-ess-r-mode-map
         ("C-|" . pipe_R_operator))
  :preface
  ;; H/T https://emacs.stackexchange.com/a/8055
  (defun pipe_R_operator ()
    "R - %>% operator or 'then' pipe operator"
    (interactive)
    (just-one-space 1)
    (insert "%>%")
    ;; (reindent-then-newline-and-indent)
    )
  )
;; (setq ess-view--spreadsheet-program "C:/Program Files/LibreOffice 5/program/scalc.exe")
;; Actually, let's save some keypresses. Improved with ess-smart-underscore
;; (add-hook 'ess-mode-hook ;; Disable _ being replaced with <-
;;           (lambda ()
;;             (ess-toggle-underscore nil)))
;; (define-key ess-r-mode-map "_" #'ess-insert-assign)
;; (define-key inferior-ess-r-mode-map "_" #'ess-insert-assign)

;; Rmarkdown
(use-package poly-markdown
  :defer t)
(use-package poly-R
  :defer t
  :after poly-markdown
  :config
  (add-to-list 'auto-mode-alist '("\\.Rmd" . poly-markdown+r-mode))
  :preface
  ;; H/T https://emacs.stackexchange.com/a/27419/28438
  (defun jo/insert-r-chunk ()
    "Insert an R chunk in Rmarkdown"
    (interactive)
    (insert "```{r}\n\n```")
    (forward-line -1))

  (defun jo/insert-rchunk-header (option)
    "Add an R chunk header option"
    (save-excursion
      (search-backward "`{r")
      (move-end-of-line 1)
      (backward-char)
      (insert (concat ", " option))))

  (defun jo/select-rchunk-header ()
    "Using ivy, select an R chunk header option, which is then inserted"
    (interactive)
    (ivy-read "Chunk options: "
	      '(("include -- prevent code & results from appearing" . "include = F")
	        ("echo -- prevent code, but show results" . "echo = F")
	        ("eval -- don't run the code" . "eval = F")
	        ("cache -- cache results for future knits" . "cache = T")
	        ("message -- prevent messages from appearing" . "message = F")
	        ("warning -- prevent warnings from appearing" . "warning = F"))
	      :action (lambda (x) (jo/insert-rchunk-header (cdr x)))))
  ;; In Rmarkdown files, insert new R chunks and set their options
  :bind (:map poly-markdown+r-mode-map
              ("C-c r" . 'jo/insert-r-chunk)
              ("C-c h" . 'jo/select-rchunk-header)))

;; When I'm working on R in multiple frames, reuse the R process buffer
;; if it's anywhere. There appears to be a bug in ESS where it doesn't
;; go back to the original frame.
(setq display-buffer-alist
      `(("*R"
       (display-buffer-reuse-window)
       (reusable-frames . visible))))
