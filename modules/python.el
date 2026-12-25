;;; python.el --- elpy, jedi and Python shell settings

;; Moved out of init.el unchanged, December 2026. Not loaded unless its line
;; at the end of init.el is uncommented.
;;
;; Review before re-enabling:
;; - elpy and jedi overlap. Pick one, or try the built-in eglot instead.
;; - elpy is enabled by advice on python-mode, so showing a Python source block
;;   in an org file is enough to load it.
;; - The py-* variables are only for the bundled python-mode.el-6.1.2, which is
;;   commented out. They also point at Python 2.7 and 3.6.
;; - Check that "python3" is the right command on Windows.
;; - The python-shell-completion-* settings are for an old IPython setup.

;;; PYTHON *******************************************************************

;; Use my latest version of python-mode
;; (setq py-install-directory "~/.emacs.d/python-mode.el-6.1.2")
;; (add-to-list 'load-path py-install-directory)
;; (require 'python-mode)

(defun jo/python-shell-send-line-and-next ()
  "Send a line of code to the shell and advance to the next line, ignoring indentation"
  (interactive)
  (let (start end)
    (save-excursion
      (back-to-indentation)
      (setq start (point))
      (move-end-of-line nil)
      (setq end (point))
      (kill-ring-save start end)
      (with-current-buffer "*Python*"
	(end-of-buffer)
        (yank)
	(comint-send-input)))
    (move-end-of-line nil)
    (next-line)))

(add-hook 'python-mode-hook
	  #'(lambda ()
	      (define-key python-mode-map (kbd "<C-return>") 'jo/python-shell-send-line-and-next)))

;; (defun jo/test () ;; use Elisp to run something in an R command and get the results
;;   (interactive) ;; Ultimately, I want completion in piped expressions
;;   (let ((proc (ess-get-next-available-process)))
;;     (let ((buf (get-buffer-create " *ess-command-output*")))
;;       (with-current-buffer (process-buffer proc)
;; 	(ess-command "names(intran)\n" buf))
;;       (with-current-buffer buf
;; 	(kill-ring-save (point-min) (point-max))))))

(setq
;; python-shell-interpreter-args "-colors NoColor"
;; python-shell-prompt-regexp "In \\[[0-9]+\\]: "
;; python-shell-prompt-output-regexp "Out\\[[0-9]+\\]: "
python-shell-completion-setup-code
  "from IPython.core.completerlib import module_completion"
python-shell-completion-module-string-code
  "';'.join(module_completion('''%s'''))\n"
python-shell-completion-string-code
  "';'.join(get_ipython().Completer.all_completions('''%s'''))\n"
  )

(when mswindows-p
  (setq py-python2-command "C:/Python27/python"
        py-python3-command "C:/Python36/python"
        py-shell-toggle-2 "C:/Python36/python"))
;; (setq-default py-shell-name "ipython")
;; (setq-default py-which-bufname "IPython")

(setq python-shell-interpreter "python3")
(setq python-environment-virtualenv (quote ("python3" "-m" "venv")))

(when (executable-find "ipython3")
  (setq python-shell-interpreter "ipython3"))

(use-package company-jedi
  :ensure t
  :config
  :hook
  ((python-mode . jedi:setup))
  :init
  (setq jedi:complete-on-dot t)
  ;;(setq jedi:use-shortcuts t)
  (add-hook 'python-mode-hook
            (lambda () (add-to-list 'company-backends 'company-jedi))))

(use-package elpy
  :defer t
  :init
  (advice-add 'python-mode :before 'elpy-enable)
  :custom
  (elpy-rpc-python-command "python3"))
