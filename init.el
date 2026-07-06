

;;;;
;;;; Setup
;;;;

;;; Some variables to allow different config between Windows & Linux
(defvar mswindows-p (string-match "windows" (symbol-name system-type)))
(defvar linux-p (string-match "linux" (symbol-name system-type)))

;; Set up packages
(package-initialize)
;; Small speedup:
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Package-Installation.html
(setq package-enable-at-startup nil)
(let* ((no-ssl (and (memq system-type '(windows-nt ms-dos))
                    (not (gnutls-available-p))))
       (proto (if no-ssl "http" "https")))
  ;; Comment/uncomment these two lines to enable/disable MELPA and MELPA Stable as desired
  (add-to-list 'package-archives (cons "melpa" (concat proto "://melpa.org/packages/")) t)
  ;; (add-to-list 'package-archives (cons "melpa-stable" (concat proto "://stable.melpa.org/packages/")) t)
  )

;; https://www.emacswiki.org/emacs/LoadPath
(let ((default-directory  "~/.emacs.d/lisp/"))
  (normal-top-level-add-to-load-path '("."))
  (normal-top-level-add-subdirs-to-load-path))

;; Use Package ;;;;;;;;;;;;;;;;;;;;;;;;;;;
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
(setq use-package-verbose t)
(setq use-package-always-ensure t)
(eval-when-compile
  (require 'use-package))
;; (use-package auto-compile
  ;; :config (auto-compile-on-load-mode))

;; To hide minor mode lighters
(use-package diminish)

;; Used to be in custom.el
(custom-set-variables
 '(ansi-color-names-vector
   ["#212526" "#ff4b4b" "#b4fa70" "#fce94f" "#729fcf" "#e090d7" "#8cc4ff" "#eeeeec"])
 '(csv-separators '("," "|"))
 '(custom-enabled-themes '(tsdh-dark))
 '(dired-listing-switches "-alh")
 '(ess-R-font-lock-keywords
   '((ess-R-fl-keyword:keywords . t) (ess-R-fl-keyword:constants . t)
     (ess-R-fl-keyword:modifiers . t) (ess-R-fl-keyword:fun-defs . t)
     (ess-R-fl-keyword:assign-ops . t) (ess-R-fl-keyword:%op% . t)
     (ess-fl-keyword:fun-calls) (ess-fl-keyword:numbers . t)
     (ess-fl-keyword:operators . t) (ess-fl-keyword:delimiters . t)
     (ess-fl-keyword:=) (ess-R-fl-keyword:F&T)))
 '(package-selected-packages nil)
 '(safe-local-variable-values
   '((eval face-remap-add-relative 'default :family "Calibri")
     (buffer-face-mode-face :family "Calibri" :height 120)
     (buffer-face-mode-face :family "Ariel" :height 120)))
 '(tool-bar-mode nil))

;;;;
;;;; Minor tweaks to improve emacs
;;;;

;; Suppress the welcome screen
(setq inhibit-startup-message t)

;; Don't litter my hard drive with backup files
(setq
 backup-by-copying t			; don't clobber symlinks
 backup-directory-alist
 '(("." . "~/.emacs.d/saves/"))		; don't litter my fs tree
 delete-old-versions t
 kept-new-versions 6
 kept-old-versions 2
 version-control t)			; use versioned backups

;; https://www.emacswiki.org/emacs/ShowParenMode
(show-paren-mode 1)

;; show cursor position within line
(column-number-mode 1)

;; Enable narrow-to-region, but I don't know why I'd use it :)
(put 'narrow-to-region 'disabled nil)

;; C-u C-space C-space to repeart popping mark instead of C-u C-space C-u C-space
(setq set-mark-command-repeat-pop 1)

;; Globally Enable hi-lock mode. M-s h . to highlight symbol found
;; near point. M-s h u to unhighlight something
(global-hi-lock-mode 1)

;; show buffer file name in title bar
(setq frame-title-format
      '((:eval (if (buffer-file-name)
                   (abbreviate-file-name (buffer-file-name))
                 "%b"))))

;; https://www.emacswiki.org/emacs/BackToIndentationOrBeginning
(defun back-to-indentation-or-beginning () (interactive)
       (if (= (point) (progn (back-to-indentation) (point)))
	   (beginning-of-line)))
(global-set-key (kbd "<home>") 'back-to-indentation-or-beginning)
(global-set-key (kbd "C-a") 'back-to-indentation-or-beginning)

;; http://ergoemacs.org/emacs/emacs_hyper_super_keys.html
;; make PC keyboard's Win key or other to type Super or Hyper, for emacs running on Windows.
(setq w32-pass-lwindow-to-system nil)
(setq w32-lwindow-modifier 'super) ; Left Windows key

(setq w32-pass-rwindow-to-system nil)
(setq w32-rwindow-modifier 'super) ; Right Windows key

(global-auto-revert-mode t)

(when mswindows-p
  (setq find-program "C:/tools/msys64/usr/bin/find.exe"))

(require 'server)
(unless (server-running-p) (server-start))

(defmacro set-initial-dimensions (height-lines)
  `(setq initial-frame-alist
        '(
          (tool-bar-lines . 0)
          (width . 106) ; chars
          (height . ,height-lines) ; lines
          (left . 50)
          (top . 0)))
  `(setq default-frame-alist
        '(
          (tool-bar-lines . 0)
          (width . 106)
          (height . ,height-lines)
          (left . 50)
          (top . 0))))

;; Now that I'm running an emacs daemon, it's running init without
;; (display-graphic-p) being true, so my frame size is wrong.
;; We can use this hook, but it doesn't work for the first frame:
;; https://www.reddit.com/r/emacs/comments/6lxf9b/question_emacsclient_and_connection_hooks/
;; We'll just live with this for now:
(add-hook 'before-make-frame-hook
          #'(lambda ()
              (message "BEFORE FRAME HOOK")
              (if (display-graphic-p)
                  ;; Hack to set frame height to 53 on my laptop
                  (if (string= (system-name) "JOSTER")
	              (set-initial-dimensions 53)
                    ;; Set frame height to 65 on a 1080p monitor
                    (set-initial-dimensions 65)))))

(setq abbrev-file-name             ;; tell emacs where to read abbrev
      "~/.emacs.d/abbrev_defs")    ;; definitions from...

;; Don't show the tool bar
(when (display-graphic-p)
  (tool-bar-mode -1))

;; to supress ElDoc in mode line
(eval-after-load "eldoc"
  '(diminish 'eldoc-mode))

;; H/T https://news.ycombinator.com/item?id=22883750
;; Handling of spaces
(setq-default show-trailing-whitespace 't)
;; H/T https://emacs.stackexchange.com/q/37069/28438
(defun jo/hide-trailing-whitespace-maybe ()
  "Disable 'show-trailing-whitespace' in selected modes."
  (when (derived-mode-p 'shell-mode
                        'comint-mode
                        'magit-popup-mode
                        'tabulated-list-mode)
    (setq show-trailing-whitespace nil)))
(add-hook 'after-change-major-mode-hook
          'jo/hide-trailing-whitespace-maybe)
(setq-default indicate-empty-lines 't)
;; try not to use tab characters ever when formatting code
(setq-default indent-tabs-mode nil)
(setq-default require-final-newline 'ask)
(setq-default mode-require-final-newline 'ask)

;; SETUP: choco install adobe-source-sans
(custom-set-faces
 '(default ((t (:family "Hack" :foundry "outline" :slant normal :weight normal :height 98 :width normal))))
 '(aw-leading-char-face ((t (:inherit ace-jump-face-foreground :height 3.0))))
 '(fixed-pitch ((t (:family "Hack" :height 160))))
 '(ivy-highlight-face ((t (:inherit highlight :background "dark sea green"))))
 '(org-level-1 ((t (:inherit default :weight bold :height 1.5 :foreground "DarkSlateGray1"))))
 '(org-level-2 ((t (:inherit default :weight bold :height 1.25 :foreground "bisque1"))))
 '(org-level-3 ((t (:inherit default :weight bold :height 1.1))))
 )
(use-package evil
  :init
  (setq evil-want-integration t
        evil-want-keybinding nil  ; let evil-collection handle this
        evil-want-C-u-scroll t)   ; C-u = scroll up, vim-style
  :config
  (evil-mode 1))

;; Adds key bindings for special modes
(use-package evil-collection
  :after evil
  :config
  (evil-collection-init))  ; auto-configures org, dired, magit, etc.

;; Makes org-mode work a bit better
(use-package evil-org
  :after org
  :hook (org-mode . evil-org-mode)
  :config
  (require 'evil-org-agenda)
  (evil-org-set-key-theme '(navigation insert textobjects additional calendar))
  (evil-org-agenda-set-keys))

;;;;
;;;; Major modes
;;;;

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

;;; ORG ***********************************************************************

;; Set up some stuff for org-mode
;; Org-mode reboot. Stripping away all the copy/pasted org settings and building back what I actually use.
;; (load "help-init") ;; helper functions for some org-mode stuff
;; (setq org-export-backends (quote (ascii html latex icalendar md)))
(require 'org)
(add-to-list 'auto-mode-alist '("\\.org$" . org-mode))
(define-key global-map "\C-cl" 'org-store-link)
(global-set-key "\C-cb" 'org-iswitchb)
;;(define-key global-map "\C-ca" 'org-agenda)
(global-set-key (kbd "<f12>") 'org-agenda)

(setq org-log-done t)
;; Save clock history across Emacs sessions
(setq org-clock-persist 'history)
(org-clock-persistence-insinuate)

;; Make Org pretty H/T https://zzamboni.org/post/beautifying-org-mode-in-emacs/

;; Hide /.../ and *...*
(setq org-hide-emphasis-markers t)
;; (use-package org-bullets
;;   :config
;;   (add-hook 'org-mode-hook (lambda () (org-bullets-mode 1))))
;; (let* ((variable-tuple
;;         (cond ((x-list-fonts "DejaVu Sans")         '(:font "DejaVu Sans"))
;;               ((x-list-fonts "SourceSans3VF") '(:font "SourceSans3VF"))
;;               ((x-list-fonts "Lucida Grande")   '(:font "Lucida Grande"))
;;               ;;((x-list-fonts "Verdana")         '(:font "Verdana"))
;;               ;;((x-family-fonts "Sans Serif")    '(:family "Sans Serif"))
;;               (nil (warn "Cannot find a Sans Serif Font.  Install Source Sans Pro."))))
;;        (base-font-color     (face-foreground 'default nil 'default))
;;        (headline           `(:inherit default :weight bold :foreground ,base-font-color)))

;;   (custom-theme-set-faces
;;    'user
;;    `(org-level-8 ((t (,@headline ,@variable-tuple))))
;;    `(org-level-7 ((t (,@headline ,@variable-tuple))))
;;    `(org-level-6 ((t (,@headline ,@variable-tuple))))
;;    `(org-level-5 ((t (,@headline ,@variable-tuple))))
;;    `(org-level-4 ((t (,@headline ,@variable-tuple :height 1))))
;;    `(org-level-3 ((t (,@headline ,@variable-tuple :height 1.1))))
;;    `(org-level-2 ((t (,@headline ,@variable-tuple :height 1.25))))
;;    `(org-level-1 ((t (,@headline ,@variable-tuple :height 1.5))))
;;    `(org-document-title ((t (,@headline ,@variable-tuple :height 2.0 :underline nil))))))

;; Tweak the fonts for some particular areas to use fixed-pitch font
;; (custom-theme-set-faces
;;  'user
;;  '(org-block ((t (:inherit fixed-pitch))))
;;  '(org-code ((t (:inherit (shadow fixed-pitch)))))
;;  '(org-document-info ((t (:foreground "dark orange"))))
;;  '(org-document-info-keyword ((t (:inherit (shadow fixed-pitch)))))
;;  '(org-indent ((t (:inherit (org-hide fixed-pitch)))))
;;  '(org-link ((t (:foreground "royal blue" :underline t))))
;;  '(org-meta-line ((t (:inherit (font-lock-comment-face fixed-pitch)))))
;;  '(org-property-value ((t (:inherit fixed-pitch))) t)
;;  '(org-special-keyword ((t (:inherit (font-lock-comment-face fixed-pitch)))))
;;  '(org-table ((t (:inherit fixed-pitch :foreground "#83a598"))))
;;  '(org-tag ((t (:inherit (shadow fixed-pitch) :weight bold :height 0.8))))
;;  '(org-verbatim ((t (:inherit (shadow fixed-pitch))))))

;; Use non-monospaced font for org
;; (add-hook 'org-mode-hook 'variable-pitch-mode)

;; Align tags right next to the headline. Helpful for variable-pitch-mode
(setq org-tags-column 50)

;; Line wrap org
(add-hook 'org-mode-hook 'visual-line-mode)

(when mswindows-p
  ;; ~/docs is a symlink convention I use for command line use which
  ;; goes to wherever my Windows Documents folder is. Currently,
  ;; that's in OneDrive, so it's really obnoxious to navigate to on
  ;; the CL
  (setq org-directory "~/org"))

;; Use org-habit, only because norang depends on it for now
;; (add-to-list 'org-modules 'org-habit)

;; Org-mode refiling across files
;; http://permalink.gmane.org/gmane.emacs.orgmode/34029
(setq org-refile-targets '((nil :maxlevel . 2)
                                ; all top-level headlines in the
                                ; current buffer are used (first) as a
                                ; refile target
                           (org-agenda-files :maxlevel . 2)))

;; provide refile targets as paths, including the file name
;; (without directory) as level 1 of the path
(setq org-refile-use-outline-path 'file)

(setq org-outline-path-complete-in-steps nil)

;; allow to create new nodes (must be confirmed by the user) as
;; refile targets
(setq org-refile-allow-creating-parent-nodes 'confirm)

;; refile only within the current buffer
(defun my/org-refile-within-current-buffer ()
  "Move the entry at point to another heading in the current buffer."
  (interactive)
  (let ((org-refile-targets '((nil :maxlevel . 5))))
    (org-refile)))

;; Set up Org-mode Capture
(setq org-default-notes-file (concat org-directory "/inbox.org"))
(define-key global-map "\C-cc" 'org-capture)
;; org-mode capture templates
(setq org-capture-templates
      `(("i" "Inbox" entry (file ,(concat org-directory "/inbox.org"))
             "* TODO %?\n  %U")
	("s" "Snippet" entry (file ,(concat org-directory "/inbox.org"))
             "* TODO %?\n  %x\n  %U")
        ("j" "Journal" entry (file+datetree ,(concat org-directory "/journal.org"))
	 "* %U\n%?")))

;; Set the agenda files, concating org-directory since it's different
;; between linux and windows
(setq org-agenda-files
   (mapcar #'(lambda (file) (concat org-directory file))
    '("/personal.org" "/work.org" "/house.org" "/inbox.org")))

;; Custom Agenda: http://doc.norang.ca/org-mode.html#CustomAgendaViewSetup
;; (setq org-agenda-custom-commands
;;       (quote (("N" "Notes" tags "NOTE"
;;                ((org-agenda-overriding-header "Notes")
;;                 (org-tags-match-list-sublevels t)))
;;               ("h" "Habits" tags-todo "STYLE=\"habit\""
;;                ((org-agenda-overriding-header "Habits")
;;                 (org-agenda-sorting-strategy
;;                  '(todo-state-down effort-up category-keep))))
;; 	      ("w" "Test"
;;                ((tags "REFILE"
;;                       ((org-agenda-overriding-header "Tasks to Refile")
;;                        (org-tags-match-list-sublevels nil)))))
;;               ("\\" "Agenda"
;;                ((agenda "" nil)
;;                 (tags "REFILE"
;;                       ((org-agenda-overriding-header "Tasks to Refile")
;;                        (org-tags-match-list-sublevels nil)))
;;                 (tags-todo "-CANCELLED/!"
;;                            ((org-agenda-overriding-header "Stuck Projects")
;;                             (org-agenda-skip-function 'bh/skip-non-stuck-projects)
;;                             (org-agenda-sorting-strategy
;;                              '(category-keep))))
;;                 (tags-todo "-HOLD-CANCELLED/!"
;;                            ((org-agenda-overriding-header "Projects")
;;                             (org-agenda-skip-function 'bh/skip-non-projects)
;;                             (org-tags-match-list-sublevels 'indented)
;;                             (org-agenda-sorting-strategy
;;                              '(category-keep))))
;;                 (tags-todo "-CANCELLED/!NEXT"
;;                            ((org-agenda-overriding-header (concat "Project Next Tasks"
;;                                                                   (if bh/hide-scheduled-and-waiting-next-tasks
;;                                                                       ""
;;                                                                     " (including WAITING and SCHEDULED tasks)")))
;;                             (org-agenda-skip-function 'bh/skip-projects-and-habits-and-single-tasks)
;;                             (org-tags-match-list-sublevels t)
;;                             (org-agenda-todo-ignore-scheduled bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-deadlines bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-with-date bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-sorting-strategy
;;                              '(todo-state-down effort-up category-keep))))
;;                 (tags-todo "-REFILE-CANCELLED-WAITING-HOLD/!"
;;                            ((org-agenda-overriding-header (concat "Project Subtasks"
;;                                                                   (if bh/hide-scheduled-and-waiting-next-tasks
;;                                                                       ""
;;                                                                     " (including WAITING and SCHEDULED tasks)")))
;;                             (org-agenda-skip-function 'bh/skip-non-project-tasks)
;;                             (org-agenda-todo-ignore-scheduled bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-deadlines bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-with-date bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-sorting-strategy
;;                              '(category-keep))))
;;                 (tags-todo "-REFILE-CANCELLED-WAITING-HOLD/!"
;;                            ((org-agenda-overriding-header (concat "Standalone Tasks"
;;                                                                   (if bh/hide-scheduled-and-waiting-next-tasks
;;                                                                       ""
;;                                                                     " (including WAITING and SCHEDULED tasks)")))
;;                             (org-agenda-skip-function 'bh/skip-project-tasks)
;;                             (org-agenda-todo-ignore-scheduled bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-deadlines bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-with-date bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-sorting-strategy
;;                              '(category-keep))))
;;                 (tags-todo "-CANCELLED+WAITING|HOLD/!"
;;                            ((org-agenda-overriding-header (concat "Waiting and Postponed Tasks"
;;                                                                   (if bh/hide-scheduled-and-waiting-next-tasks
;;                                                                       ""
;;                                                                     " (including WAITING and SCHEDULED tasks)")))
;;                             (org-agenda-skip-function 'bh/skip-non-tasks)
;;                             (org-tags-match-list-sublevels nil)
;;                             (org-agenda-todo-ignore-scheduled bh/hide-scheduled-and-waiting-next-tasks)
;;                             (org-agenda-todo-ignore-deadlines bh/hide-scheduled-and-waiting-next-tasks)))
;;                 (todo "DONE"
;;                       ((org-agenda-overriding-header "Tasks to Archive")
;;                        ;; (org-agenda-skip-function 'bh/skip-non-archivable-tasks)
;;                        ;; (org-tags-match-list-sublevels nil)
;;                        )))
;;                nil))))

;; http://nflath.com/2010/03/org-mode-2/
;; (setq org-blank-before-new-entry '((heading . nil) (plain-list-item . nil)))
(setq org-insert-heading-respect-content t)
(setq org-return-follows-link t)

;; for Org-Mobile
(setq org-mobile-directory "~/Dropbox/org")
;; Don't add id properties to things
(setq org-mobile-force-id-on-agenda-items nil)

;; virtual indentation according to outline level. by default
(setq-default org-startup-indented t
              org-adapt-indentation t
              org-indent-indentation-per-level 3)

(defun my/journal-insert-today ()
  "Append a new day entry at level 2 and a blank level 3."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))

  (goto-char (point-max))
  (unless (bolp)
    (insert "\n"))

  ;; Insert explicit level-2 heading
  (insert "** " (format-time-string "%Y-%m-%d %A") "\n")
  (insert "*** ")
  )

(defun my/org-journal-new-entry ()
  "Insert a new 3rd-level journal entry at the end of the current Org file.
and leaves point after the stars, ready for the headline text."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "This function only works in Org mode"))

  (goto-char (point-max))
  (unless (bolp)
    (insert "\n"))
  (insert "*** \n")
  (insert (format-time-string "[%Y-%m-%d %a %H:%M]\n"))
  (forward-line -2)
  (end-of-line))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c J") #'my/journal-insert-today)
  (define-key org-mode-map (kbd "C-c j") #'my/org-journal-new-entry))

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

;; http://ess.r-project.org/Manual/ess.html#Command-History
;; For R and any other comint buffers: type a prefix and search for matches
;; in the command history
(eval-after-load "comint"
  '(progn
     (define-key comint-mode-map [up]
       'comint-previous-matching-input-from-input)
     (define-key comint-mode-map [down]
       'comint-next-matching-input-from-input)
     ))

;;;;
;;;; Less big packages and configuration
;;;;

; Use the default web browser
(when linux-p
  (setq browse-url-browser-function 'browse-url-generic
	browse-url-generic-program "gnome-www-browser"))

; On windows, set up paths to get git to work
(when mswindows-p
  ;;(setq explicit-shell-file-name
  ;;    "C:/Program Files (x86)/Git/bin/bash.exe")
  ;;(setq shell-file-name explicit-shell-file-name)
  ;(setq default-directory (concat (file-name-as-directory (getenv "UserProfile")) "AppData/Roaming" ))
  (setq default-directory (getenv "UserProfile"))
  (setenv "GIT_ASKPASS" "git-gui--askpass") ;; Use GUI to ask for credentials
  (setenv "SSH_ASKPASS" "git-gui--askpass") ;; Use GUI to ask for SSH key credentials
  ;;(add-to-list 'exec-path "C:/Program Files (x86)/Git/bin")
  (setq directory-abbrev-alist
        '(("c:/Users/josterhouse/OneDrive - LaSalle Company, Inc/Documents" .
           "c:/Users/josterhouse/docs")))
)

(defun jo/git-sync ()
  "For use with org to synchronize to git repo"
  (interactive)
  (let ((system (downcase (system-name))))
    ;; If git status is not blank, then commit all changed files
    (if (magit-git-string "status" "-s" "-uno") ; -s(hort) -uno (no unstaged files)
	(magit-run-git "commit" "-a" (format "--message='%s'" system)))
    (magit-pull-from-upstream nil)
    (magit-push-current-to-upstream nil)))

;; CSV-mode
(add-to-list 'auto-mode-alist '("\\.[Cc][Ss][Vv]\\'" . csv-mode))
(autoload 'csv-mode "csv-mode"
  "Major mode for editing comma-separated value files." t)

;; JQ mode for json. Installed for use with restclient
(use-package jq-mode)

;; REST-client
(use-package restclient
  :mode ("\\.http\\'" . restclient-mode))

;; Lilypond
(autoload 'LilyPond-mode "lilypond-mode")
(setq auto-mode-alist
      (cons '("\\.ly$" . LilyPond-mode) auto-mode-alist))

(add-hook 'LilyPond-mode-hook (lambda () (turn-on-font-lock)))

;; hunspell
(when mswindows-p
  (add-to-list 'exec-path "C:/hunspell/bin/"))
(setq ispell-program-name "hunspell")
;; In Windows, moving toward using WSL for linux-native programs.
;; SETUP: instal WSL, install hunspell in WSL
;;        Add bat files in C:\wsl-bin
(when mswindows-p
  (add-to-list 'exec-path "C:/wsl-bin")
  (setenv "PATH" (concat "C:\\wsl-bin;" (getenv "PATH")))
  (setq ispell-program-name "hunspell")
  (setq ispell-alternate-dictionary "//wsl$/Ubuntu/usr/share/dict/words")

  ;; Configure grep for Unix-style
  (setq grep-use-null-device nil)
  (setq null-device "/dev/null"))

;; ivy is already enabling recentf for virtual buffers, but I want to
;; increase the number of items saved and exclude org-mode archives
(require 'recentf)
(setq recentf-max-saved-items 100)
(add-to-list 'recentf-exclude "\.org_archive$")
(recentf-mode)

;; Done with IDO for now. Let's try Ivy
(use-package ivy
  :custom
  (ivy-use-virtual-buffers t)
  (ivy-count-format "(%d/%d) ")
  (counsel-find-file-ignore-regexp "\\.R~\\'")
  :diminish ivy-mode
  :config
  (ivy-mode))

(use-package swiper
  :after ivy
  :bind ("C-s" . swiper))

(use-package counsel
  :after ivy
  :diminish counsel-mode
  :config (counsel-mode))

(use-package avy
  :ensure t
  :bind (("M-s" . avy-goto-char-timer)))


;; H/T https://emacs.stackexchange.com/a/17671/28438
(defun jo/describe-char-at-mouse (event)
  (interactive "e")
  (let* ((mouse-pos  (event-start event))
         (pos-pt     (posn-point mouse-pos)))
    (describe-char pos-pt)))

;; C-mouse-1
(global-set-key [(control down-mouse-1)] 'ignore)
(global-set-key [(control mouse-1)] 'jo/describe-char-at-mouse)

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

(use-package company
  :config
  (setq company-backends (delete 'company-ispell company-backends))
  (add-hook 'after-init-hook 'global-company-mode)
  (add-hook 'org-mode-hook
            (lambda ()
              (setq-local company-backends
                          (delete 'company-capf company-backends)))))

;; jump-char: like f and F in vim
(use-package jump-char
  :bind (("M-m" . 'jump-char-forward)
         ("M-M" . 'jump-char-backward)))

;; Automatically hide details. '(' to toggle hide/show details
(add-hook 'dired-mode-hook
          (lambda ()
            (dired-hide-details-mode)
            (dired-sort-toggle-or-edit)))

(use-package dired-subtree
  :ensure t
  :bind (:map dired-mode-map
              ("i" . dired-subtree-insert)
              (";" . dired-subtree-remove)
              ("<tab>" . dired-subtree-toggle)
              ("<backtab>" . dired-subtree-cycle)))

;; ACE jump and window settings
(use-package ace-jump-mode
  :bind ("C-c SPC" . 'ace-jump-mode))

(use-package ace-window
  :bind (("C-x o" . 'ace-window)
         ("M-o" . 'other-window))
  :custom
  ;; Use the home row for ace-window
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  ;; Don't have me jump to the window I'm in
  (aw-ignore-current t))

;; Magit
(use-package magit
  :defer t
  :bind ("C-x g" . 'magit-status)
  :diminish 'auto-revert-mode
  )

;; Ledger Mode
(use-package hledger-mode
  :ensure t
  :mode ("\\.journal\\'" "\\.hledger\\'")
  :init
  (setq hledger-jfile "~/path/to/your/journal-file.journal")
  :bind (("C-c j" . hledger-run-command)
         :map hledger-mode-map
         ("C-c e" . hledger-jentry)
         ("M-p" . hledger-backward-entry)
         ("M-n" . hledger-next-or-new-entry)))

;; (global-set-key (kbd "C-x g") 'magit-status)

;; https://www.emacswiki.org/emacs/EmacsAsDaemon#toc10
;; define function to shutdown emacs server instance
(defun server-shutdown ()
  "Save buffers, Quit, and Shutdown (kill) server"
  (interactive)
  (if (y-or-n-p "Kill all emacs and server? ")
      (progn
        (save-some-buffers)
        (kill-emacs)))
  )
(global-set-key (kbd "C-x C-c") 'server-shutdown)

;; H/T https://www.reddit.com/r/emacs/comments/6zvw4d/dmyhd9y/
;; Scroll grep buffer past super-long find command
(defun jo/rgrep-skip-gibberish-hook (&rest _)
  (when isearch-mode (isearch-exit))
  (select-window (get-buffer-window "*grep*"))
  (goto-char (point-min))
  (next-logical-line 4)
  (recenter 0)
  (select-window (next-window)))
;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Advising-Functions.html
(advice-add 'rgrep :after #'jo/rgrep-skip-gibberish-hook)

(use-package yaml-mode
  :mode ("\\.yml$" . yaml-mode))
