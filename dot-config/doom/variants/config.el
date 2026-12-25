;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-
;; ========= Functions ========= {{{
(defun dr/restore-session()
  (interactive)
  (progn (doom-load-session "/home/davide/.config/emacs/.local/etc/workspaces/agenda")))

(defun dr/ispell-settings()
  (after! ispell
    (setq ispell-program-name "hunspell"
          ispell-dictionary "en_GB,en_US,it_IT,italiano,english"
          ispell-extra-args '("--sug-mode=ultra"))
    (ispell-set-spellchecker-params)
    (ispell-hunspell-add-multi-dic "en_GB,en_US,it_IT,italiano,english")
    (setq ispell-personal-dictionary "~/.local/share/hunspell_personal")
    ;; (remove-hook 'text-mode-hook #'flyspell-mode)
    ;; (remove-hook 'org-mode-hook #'flyspell-mode)
    ))

(defun dr/high-resources()
  (setq display-line-numbers-type 'relative)
  (dr/ispell-settings)
  (add-hook! 'org-mode-hook #'turn-on-org-cdlatex)
  )

(defun bram85-magit-find-file-as-of (datetime)
  (interactive (list (org-read-date)))
  (let ((rev (format "HEAD@{%s}" datetime)))
    (magit-find-file rev (magit-read-file-from-rev rev "File: "))))

(defun dr/run-with-python ()
  "Set the default comli-command to run the current file with python"
  (setq-local compile-command
              (concat "python "
                      (when buffer-file-name
                        (shell-quote-argument buffer-file-name)))))
(add-hook 'python-mode-hook 'dr/run-with-python)

(defun dr/toggle-theme ()
  "Light/dark theme toggle"
  (interactive)
  (if (eq (car custom-enabled-themes) dr/dark-theme)
      (load-theme dr/light-theme)
    (load-theme dr/dark-theme)))

(defun dr/progmode ()
  (interactive)
  (setopt display-fill-column-indicator-column 99)
  (display-fill-column-indicator--turn-on)
  ;; (display-fill-column-indicator-mode)
  (visual-line-fill-column-mode 0))
;; }}}
;; ========= Bootstraps ========= {{{
(setq dr/font-size 12
      dr/main-font-family "Liberation Mono"
      dr/big-font-family "Liberation Mono"
      dr/serif-font-family "Liberation Serif"
      dr/variable-pitch-font-family "Liberation Sans"
      ;; dr/main-font-family "Iosevka Nerd Font Mono"
      ;; dr/big-font-family "Iosevka Nerd Font Mono"
      ;; dr/serif-font-family "IosevkaTermSlab Nerd Font Mono"
      ;; dr/variable-pitch-font-family "Iosevka Nerd Font Mono"
      dr/symbol-font-family "Symbols Nerd Font"
      dr/light-theme 'leuven
      dr/dark-theme 'tokyo-night
      dr/term-theme 'tokyo-night-day
      )

(cond
 ((or (string-equal (system-name) "jane")
      (string-equal (system-name) "wldr")
      (string-equal (system-name) "somaro"))
  (setq dr/dark-theme 'catppuccin
        dr/font-size 14)
  ;; (global-activity-watch-mode 1)
  (dr/high-resources)
  )
 )
;; }}}
;; ========= Common ========= {{{
(setq user-full-name "Davide Ragaini"
      user-mail-address "ragainidavide@gmail.com"
      ;; whitespace-line-column 500
      doom-font (font-spec :family dr/main-font-family :size dr/font-size)
      doom-big-font (font-spec :family dr/big-font-family :size (* dr/font-size 2))
      doom-serif-font (font-spec :family dr/serif-font-family :size dr/font-size)
      ;; doom-serif-font (font-spec :family "DejaVu Serif" :size dr/font-size)
      doom-variable-pitch-font (font-spec :family dr/variable-pitch-font-family :size dr/font-size)
      doom-symbol-font (font-spec :family dr/symbol-font-family :size dr/font-size)
      doom-theme dr/dark-theme
      compilation-scroll-output t
      line-spacing 2
      tab-width 4
      scroll-margin 10
      delete-by-moving-to-trash t
      trash-directory "~/.local/share/Trash/files/"
      +lookup-open-url-fn #'eww
      which-key-idle-delay 0.3
      +latex-viewers '(zathura)
      confirm-kill-emacs nil)

(add-to-list 'auto-mode-alist
             '("\\.epub\\'" . nov-mode)
             '("\\.m$" . octave-mode))

;; (set-frame-parameter (selected-frame) 'alpha '(98 . 95))
;; (add-to-list 'default-frame-alist '(alpha . (98 . 95)))

(setq auth-sources '("~/.local/share/authinfo.gpg"))
;; }}}
;; ========= Load Config Files ========= {{{
(load! "./testing.el")
(load! "load/org.el")
(load! "load/mu4e.el")
;; (load! "load/erc.el")
;; (load! "load/nov.el")
(load! "load/elfeed.el")
;; (load! "load/roam.el")
(load! "load/gptel.el")

;; (load! "load/citations.el")
;; (load! "load/emms.el")
;; (load! "load/calibredb.el")
;; (load! "load/matlab-setup.el")
;; }}}
;; ========= Global Modes ========= {{{
(blink-cursor-mode 1)
(global-auto-revert-mode 1)
(global-evil-vimish-fold-mode 1)
(global-visual-line-mode t)
(global-whitespace-mode 1)
;; }}}
;; ========= Popups Rules ========= {{{
(set-popup-rules!
  '(("^ \\*"                :slot 1 :vslot -1 :size #'+popup-shrink-to-fit)
    ("^\\*"                 :slot 1 :vslot -1 :size 0.3 :select t)
    ("^\\*Completions*"     :slot -1 :vslot -2 :ttl 0)
    ("^\\*Edit Formulas*"   :side left   :size 0.35 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*Help*"            :side bottom :size 0.25 :quit t   :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*Inferior Octave*" :side left   :size 0.40 :quit nil :slot -1 :vslot  0 :ttl 0 :select t :modeline t)
    ("^\\*Man*"             :side right  :size 0.30 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*Org Agenda*"      :side left   :size 0.40 :quit t   :slot  3 :vslot  3 :ttl 0 :select t :modeline t)
    ("^\\*Python*"          :side left   :size 0.35 :quit nil :slot -1 :vslot  0 :ttl 0 :select t :modeline t)
    ("^\\*Warnings*"        :side bottom :size 0.30 :quit t   :slot -1 :vslot -2 :ttl 0 :select nil)
    ("^\\*WoMan*"           :side right  :size 0.30 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*compilation*"     :side right  :size 0.40 :quit t   :slot  1 :vslot  0 :ttl 5 :select nil)
    ("^\\*doom:*"           :side bottom :size 0.35 :quit t   :slot  1 :vslot  0 :ttl 5 :select t :modeline t)
    ("^\\*elfeed-entry-*"   :side bottom :size 0.42 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*eshell*"          :side bottom :size 0.42 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*eww*"             :side left   :size 0.40 :quit nil :slot -1 :vslot  0 :ttl 0 :select t :modeline t)
    ("^\\*helpful*"         :side right  :size 0.40 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*image-dired*"     :side bottom :size 0.40 :quit t   :slot  1 :vslot  1 :ttl 5 :select nil)
    ("^*magit-process*"     :side right  :size 0.40 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^etc/NEWS*"           :side right  :size 0.35 :quit nil :slot -1 :vslot  0 :ttl 0 :select t)
    ("^\\*Compil\\(?:ation\\|e-Log\\)" :side right :size 0.3 :quit nil :ttl 5 :quit t)
    ("^\\*\\(?:scratch\\|Messages\\)" :ttl t)))
;; }}}
;; ========= Hooks ========= {{{
(add-hook! 'doom-load-theme-hook (set-face-foreground 'vertical-border "magenta"))
(add-hook! 'org-mode-hook (lambda () visual-line-mode 0))
;; (add-hook! 'mixed-pitch-mode-hook (whitespace-mode nil))
;; }}}
;; ========= use-package! ========= {{{
(use-package! org-yaap
  :config
  (org-yaap-mode 1))

(use-package! whitespace
  :config
  (setq
   whitespace-style '(face tabs tab-mark trailing newline newline-mark)
   whitespace-display-mappings '(
                                 (space-mark   ?\     [?\u00B7]     [?.])
                                 (space-mark   ?\xA0  [?\u00A4]     [?_])
                                 (newline-mark ?\n    [182 ?\n])
                                 (tab-mark     ?\t    [?\u00BB ?\t] [?\\ ?\t])))
  (global-whitespace-mode +1))

;; (use-package! magit-todos
;;   :after magit
;;   :config (magit-todos-mode 1))

;; (use-package! pdf-tools
;;   :config
;;   ;; (pdf-tools-install)
;;   (setq-default pdf-view-display-size 'fit-width)
;;   :custom
;;   (pdf-annot-activate-created-annotations t "automatically annotate highlights")
;;   )

;; (after! org-noter
;;   (setq
;;    org-noter-notes-search-path '("~/org/notes")
;;    org-noter-hide-other nil
;;    org-noter-separate-notes-from-heading t
;;    org-noter-always-create-frame nil)

;;   (map!
;;    :map org-noter-doc-mode-map
;;    :leader
;;    :desc "Insert note"         "m i" #'org-noter-insert-note
;;    :desc "Insert precise note" "m p" #'org-noter-insert-precise-note
;;    :desc "Go to previous note" "m k" #'org-noter-sync-prev-note
;;    :desc "Go to next note"     "m j" #'org-noter-sync-next-note
;;    :desc "Create skeleton"     "m s" #'org-noter-create-skeleton
;;    :desc "Kill session"        "m q" #'org-noter-kill-session
;;    )
;;   )

;; }}}
;; ========= Hydra ========= {{{
(defhydra doom-window-resize-hydra (:hint nil)
  "vim motion evil-window-inc/dec-width/height"
  ("h" evil-window-decrease-width)
  ("j" evil-window-increase-height)
  ("k" evil-window-decrease-height)
  ("l" evil-window-increase-width)
  ("q" nil))

(defhydra workspace-move (:hint nil)
  "vim motion workspace order"
  ("h" +workspace/swap-left)
  ("j" +workspace/swap-left)
  ("k" +workspace/swap-right)
  ("l" +workspace/swap-right)
  ("q" nil))
;; }}}
;; ========= Bindings ========= {{{
(map!
 (:prefix "SPC a"   :desc "Blink cursor"                  :n "b"   #'+nav-flash/blink-cursor)
 ;;
 (:prefix "SPC b"   :desc "+format/region"                :n "f"   #'+format/region)
 (:prefix "SPC b"   :desc "+format/buffer"                :n "F"   #'+format/buffer)
 ;;
 (:prefix "SPC d"   :desc "Dired"                         :n "d"   #'dired)
 (:prefix "SPC d"   :desc "Dired with icons"              :n "i"   #'image-dired)
 ;;
 ;; (:prefix "SPC h"   :desc "woman"                         :n "z"   #'woman)
 ;; (:prefix "C-h"     :desc "woman"                         :n "z"   #'woman)
 (:prefix "SPC h"   :desc "Man"                           :n "h"   #'man)
 (:prefix "C-h"     :desc "Man"                           :n "h"   #'man)
 ;;
 (:prefix "SPC m"   :desc "+org-todo-yesterday"           :n "y"   #'org-todo-yesterday)
 ;;
 (:prefix "SPC o"   :desc "Open elfeed"                   :n "n"   #'dr/start-elfeed)
 (:prefix "SPC o"   :desc "Elfeed"                        :n "N"   #'elfeed)
 ;;
 (:prefix "SPC w"   :desc "Doom-window-resize-hydra/body" :n "SPC" #'doom-window-resize-hydra/body)
 (:prefix "C-w"     :desc "Doom-window-resize-hydra/body" :n "SPC" #'doom-window-resize-hydra/body)
 ;;
 (:prefix "SPC t"   :desc "Toggle light/dark theme"       :n "t"   #'dr/toggle-theme)
 ;;
 (:prefix "SPC y"   :desc "Hint copy link"                :n "y"   #'link-hint-copy-link)
 (:prefix "SPC y"   :desc "Hint copy all link"            :n "a"   #'link-hint-copy-all-links)
 (:prefix "SPC y"   :desc "Hint copy link at point"       :n "p"   #'link-hint-copy-link-at-point)
 (:prefix "SPC y"   :desc "Hint copy multiple link"       :n "m"   #'link-hint-copy-multiple-links)
 ;;
 (:prefix "SPC TAB" :desc "Vim motion workspace order"    :n "m"   #'workspace-move/body)
 (:prefix "SPC TAB" :desc "Vim motion swap left"          :n "{"   #'+workspace/swap-left)
 (:prefix "SPC TAB" :desc "Vim motion swap right"         :n "}"   #'+workspace/swap-right)
 (:prefix "SPC TAB" :desc "Last workspace"                :n ";"   #'+workspace/other)

 (:prefix "SPC o l" :desc "History conversations"         :n "h"   #'dr/gptel-list-conversations)
 (:prefix "SPC o l" :desc "Conversation folder"           :n "d"   #'dr/gptel-open-directory)
 )

(evil-define-key 'normal dired-mode-map
  (kbd "TAB") 'dired-subtree-toggle
  (kbd "C-TAB") 'dired-subtree-cycle
  (kbd "S-TAB") 'dired-subtree-remove
  )
;; }}}
;; ========= Manual ========= {{{
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.
;; }}}
;; ========= Testing ========= {{{
;; (defun my/load-theme-by-display ()
;;   (mapc #'disable-theme custom-enabled-themes)
;;   (load-theme (if (display-graphic-p)
;;                   dr/dark-theme   ; GUI
;;                   dr/term-theme)          ; terminal
;;               t))

;; (add-hook 'after-init-hook #'my/load-theme-by-display)
;; (add-hook 'server-after-make-frame-hook
;;           (lambda () (my/load-theme-by-display)))

(use-package! tokyo-night
  :ensure t
  :config
  (load-theme 'tokyo-night t))
;; }}}

