(defun my/display-startup-time ()
  (message "Emacs loaded in %s with %d garbage collections."
           (format "%.2f seconds"
                   (float-time
                     (time-subtract after-init-time before-init-time)))
           gcs-done))

(add-hook 'emacs-startup-hook #'my/display-startup-time)

;; `user-emacs-directory', `package-user-dir' and the eln-cache are set in
;; early-init.el (see "Early Init").

(global-auto-revert-mode 1)
(unless (daemonp) (server-start))

;; Emacs.app started from Finder/Dock/Spotlight only gets launchd's bare
;; PATH, which has no Homebrew bin dir. package.el needs gpg right here, to
;; import the GNU ELPA keyring during `package-refresh-contents'. If gpg
;; isn't on the path that import fails silently, leaving no keyring, and
;; every signed GNU ELPA package (compat, no-littering, ...) then fails to
;; install. exec-path-from-shell below fixes the whole environment, but it
;; runs too late to help here.
(dolist (dir '("/opt/homebrew/bin" "/usr/local/bin"))
  (when (file-directory-p dir)
    (add-to-list 'exec-path dir)
    (setenv "PATH" (concat dir path-separator (getenv "PATH")))))

;; libgccjit links every .eln against GCC's support libraries (libemutls_w.a
;; and friends). Homebrew keeps those outside the linker's default search
;; path, so without LIBRARY_PATH native compilation dies with
;; "ld: library 'emutls_w' not found".
(when (and (eq system-type 'darwin)
           (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (let* ((prefix (if (file-directory-p "/opt/homebrew") "/opt/homebrew" "/usr/local"))
         (dirs (seq-filter
                #'file-directory-p
                (append (list (concat prefix "/lib/gcc/current")
                              (concat prefix "/opt/libgccjit/lib/gcc/current"))
                        ;; e.g. .../lib/gcc/current/gcc/aarch64-apple-darwin25/15
                        (file-expand-wildcards
                         (concat prefix "/lib/gcc/current/gcc/*/*"))))))
    (when dirs
      (setenv "LIBRARY_PATH"
              (mapconcat #'identity
                         (append dirs (let ((old (getenv "LIBRARY_PATH")))
                                        (and old (list old))))
                         path-separator)))))

;; Initialize package sources
(require 'package)

(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("org" . "https://orgmode.org/elpa/")
                         ("elpa" . "https://elpa.gnu.org/packages/")))

(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

;; Initialize use-package on non-Linux platforms
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)
;(setq use-package-always-defer t)
;(setq use-package-verbose t)

;; Keeps the GNU ELPA signing keys current, so package installs don't break
;; the next time upstream rotates them.
(use-package gnu-elpa-keyring-update)

;; Needed for the general package
(require 'help)

(use-package ripgrep :defer t)

(use-package exec-path-from-shell
  :ensure t
  ;; Only needed for GUI / daemon sessions, where the shell env isn't inherited.
  :if (or (memq window-system '(mac ns x)) (daemonp))
  :config
  ;; Copy any extra vars you rely on beyond the defaults (PATH, MANPATH), e.g.:
  ;; (dolist (var '("GOPATH" "LSP_USE_PLISTS"))
  ;;   (add-to-list 'exec-path-from-shell-variables var))
  (exec-path-from-shell-initialize))

(use-package gcmh
  :ensure t
  :diminish gcmh-mode
  :init
  (gcmh-mode 1)
  :custom
  (gcmh-idle-delay 5)                       ; seconds of idle before GC runs
  (gcmh-high-cons-threshold (* 100 1024 1024)) ; 100MB threshold during normal use
  (gcmh-low-cons-threshold (* 10 1024 1024))   ; 10MB threshold during idle GC
  (gcmh-verbose nil))                       ; set to t for GC messages in *Messages*

;;(use-package auto-package-update
;;  :custom
;;  (auto-package-update-interval 7)
;;  (auto-package-update-prompt-before-update t)
;;  (auto-package-update-hide-results t)
;;  :config
;;  (auto-package-update-maybe)
;;  (auto-package-update-at-time "09:00"))

(use-package no-littering)

(setq custom-file (no-littering-expand-etc-file-name "custom.el"))
(when (file-exists-p custom-file)
  (load custom-file nil 'nomessage))

(setq backup-directory-alist `(("." . ,(no-littering-expand-var-file-name "backup/")))
      auto-save-file-name-transforms `((".*" ,(no-littering-expand-var-file-name "auto-save/") t))
      backup-by-copying t                 ; avoid hardlink issues
      delete-old-versions t
      kept-new-versions 6
      kept-old-versions 2
      version-control t)                  ; numbered backups

(setq inhibit-startup-message t)

(scroll-bar-mode -1)        ; Disable visible scrollbar
(tool-bar-mode -1)          ; Disable the toolbar
(tooltip-mode -1)           ; Disable tooltips
(set-fringe-mode 10)        ; Give some breathing room

(menu-bar-mode -1)            ; Disable the menu bar

;; Set up the visible bell
(setq visible-bell t)

;; Better on-type helpers
(electric-pair-mode 1)        ; Auto-close brackets/quotes
(show-paren-mode 1)           ; Highlight matching brackets
(global-hl-line-mode 1)       ; Highlight current line
(delete-selection-mode 1)     ; Typing replaces selection

(column-number-mode)
(global-display-line-numbers-mode t)

;; Disable line numbers for some modes
(dolist (mode '(org-mode-hook
                term-mode-hook
                shell-mode-hook
                vterm-mode-hook
                ghostel-mode-hook
                eshell-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

;; Scroll settings
(setq scroll-step 1)                          ; 1 single‑line increments.
(setq scroll-conservatively 101)              ; 101 tells Emacs "don’t recenter, just scroll."
(setq scroll-margin 10)                       ; how many lines to keep above/below point before scrolling.
(setq scroll-preserve-screen-position t)      ; keeps point at the same screen position when possible (smoother feel)

(defun my/show-trailing-whitespace ()
  "Show trailing whitespace in code buffers."
  (setq show-trailing-whitespace t))

(add-hook 'prog-mode-hook #'my/show-trailing-whitespace)

;; Global defaults
(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)

(defun my/indent-ts-2 ()
  "Use 2-space indentation."
  (setq-local tab-width 2)
  (setq-local indent-tabs-mode nil))

(defun my/indent-4-spaces ()
  "Use 4-space indentation."
  (setq-local tab-width 4)
  (setq-local indent-tabs-mode nil))

(defun my/indent-go-tabs ()
  "Use tabs for Go (gofmt)."
  (setq-local tab-width 4)
  (setq-local indent-tabs-mode t))

(add-hook 'typescript-ts-mode-hook #'my/indent-ts-2)
(add-hook 'tsx-ts-mode-hook #'my/indent-ts-2)
(add-hook 'python-ts-mode-hook #'my/indent-4-spaces)
(add-hook 'rust-ts-mode-hook #'my/indent-4-spaces)
(add-hook 'go-ts-mode-hook #'my/indent-go-tabs)

(use-package recentf
  :ensure nil
  :init
  (recentf-mode 1)
  :custom
  (recentf-max-saved-items 200)
  (recentf-auto-cleanup 'never))

(use-package savehist
  :ensure nil
  :init (savehist-mode 1)
  :custom
  (savehist-additional-variables '(search-ring regexp-search-ring vertico-repeat-history))
  (savehist-autosave-interval 60))

(save-place-mode 1)

(setq uniquify-buffer-name-style 'forward)

(setq ediff-split-window-function #'split-window-horizontally)
(setq ediff-window-setup-function #'ediff-setup-windows-plain)

(defvar my/default-font-size 160)
(defvar my/default-variable-font-size 160)

(set-face-attribute 'default nil :font "Iosevka Nerd Font" :height my/default-font-size)

;; Set the fixed pitch face
(set-face-attribute 'fixed-pitch nil :font "Iosevka Nerd Font" :height my/default-font-size)

;; Set the variable pitch face
(set-face-attribute 'variable-pitch nil :font "Cantarell" :height my/default-variable-font-size :weight 'regular)

;; Give styled elements (org-modern tags, badges) room to breathe
(setq-default line-spacing 0.1)

;; Make ESC quit prompts
  (global-set-key (kbd "<escape>") 'keyboard-escape-quit)
  (global-set-key (kbd "s-f") #'consult-line)

  (defun my/yank-buffer-path (&optional root)
    "Copy the current buffer's path to the kill ring."
    (interactive)
    (if-let* ((filename (or (buffer-file-name (buffer-base-buffer))
                            (bound-and-true-p list-buffers-directory))))
        (let ((path (abbreviate-file-name
                     (if root
                         (file-relative-name filename root)
                       filename))))
          (kill-new path)
          (if (string= path (car kill-ring))
              (message "Copied path: %s" path)
            (user-error "Couldn't copy filename in current buffer")))
      (error "Couldn't find filename in current buffer")))

  (defun my/yank-buffer-path-relative-to-project (&optional include-root)
    "Copy the current buffer's path to the kill ring.
  With non-nil prefix INCLUDE-ROOT, also include the project's root."
    (interactive "P")
    (my/yank-buffer-path
     (let ((root (project-root (project-current t))))
       (if include-root
           (file-name-directory (directory-file-name root))
         root))))

  (defun my/yank-buffer-contents ()
    "Copy the whole buffer (ignoring narrowing) to the kill ring."
    (interactive)
    (kill-new (save-restriction (widen) (buffer-string)))
    (message "Copied buffer: %s" (buffer-name)))

  (defun my/find-file-in-private-config ()
    "Find file in Emacs private config directory."
    (interactive)
    (let ((default-directory (expand-file-name "~/.config/emacs/")))
      (call-interactively #'find-file)))

  (defun my/browse-in-emacsd ()
    "Browse files from `user-emacs-directory'."
    (interactive)
    (let ((default-directory (expand-file-name user-emacs-directory)))
      (call-interactively #'find-file)))

  (defun my/find-file-in-emacsd  ()
    "Find a file under `user-emacs-directory', recursively."
    (interactive)
    (let ((default-directory (expand-file-name user-emacs-directory)))
      (call-interactively #'consult-find)))

  (defun my/open-roam-dir ()
    "Find file in Roam directory."
    (interactive)
    (let ((default-directory my/org-roam-dir))
      (call-interactively #'find-file)))

  (defun my/org-roam-search ()
    "Ripgrep search in Org-roam notes."
    (interactive)
    (consult-ripgrep my/org-roam-dir))

(defun my/search-project (&optional arg)
  "Conduct a text search in the current project root.
If prefix ARG is set, prompt for a project to search in."
  (interactive "P")
  (let ((default-directory
          (if arg
              (if-let* ((projects (project-known-project-roots)))
                  (completing-read "Search project: " projects nil t)
                (user-error "There are no known projects"))
            (if-let* ((proj (project-current)))
                (project-root proj)
              default-directory))))
    (consult-ripgrep default-directory)))

(defun my/search-current-dir ()
  "Ripgrep search starting from the current buffer's directory."
  (interactive)
  (consult-ripgrep default-directory))

(defun my/search-dir ()
  "Pick a directory (recent dirs, projects, bookmarks) then ripgrep there.
Uses consult-dir's picker to choose the directory FIRST, since consult-dir
cannot redirect a ripgrep search that is already running."
  (interactive)
  (require 'consult-dir)
  (let ((default-directory (or (consult-dir--pick) default-directory)))
    (consult-ripgrep default-directory)))

(defun my/project-add-known-project ()
  "Prompt for a directory and register it as a known project."
  (interactive)
  (let ((dir (expand-file-name (read-directory-name "Add project: "))))
    ;; Use the detected project when DIR is under VC/has a marker, otherwise
    ;; fall back to a transient project so any directory can be registered.
    (project-remember-project (or (project-current nil dir)
                                  (cons 'transient dir)))
    (message "Added project: %s" dir)))

(defun my/discover-projects ()
  "Prompt for a directory and discover projects under it."
  (interactive)
  (let ((dir (read-directory-name "Discover projects under: " "~/Workspace/code")))
    ;; Pass RECURSIVE (t) so subdirectories are scanned, not just DIR's top level.
    (project-remember-projects-under dir t)
    (message "Discovered projects under: %s" dir)))

(defun my/project-recentf ()
  "Find a recent file in the current project."
  (interactive)
  (let* ((pr (project-current t))
         (root (expand-file-name (project-root pr)))
         (recent-files
          (seq-filter
           (lambda (f) (string-prefix-p root (expand-file-name f)))
           recentf-list)))
    (if recent-files
        (find-file (completing-read "Recent project file: " recent-files nil t))
      (user-error "No recent files in project %s" root))))

(defun my/project-save-buffers ()
  "Save all modified buffers belonging to the current project."
  (interactive)
  (let* ((pr (project-current t))
         (bufs (project-buffers pr))
         (count 0))
    (dolist (buf bufs)
      (when (and (buffer-file-name buf)
                 (buffer-modified-p buf))
        (with-current-buffer buf
          (save-buffer)
          (setq count (1+ count)))))
    (message "Saved %d project buffer(s)" count)))


  (use-package general
    :after evil
    :config
    (general-create-definer my/leader-keys--evil
      :keymaps '(normal insert visual emacs)
      :prefix "SPC"
      :global-prefix "M-SPC")

    ;; The evil definer only binds into evil's state maps, so with
    ;; evil-mode off there's no leader at all. Bind every leader key a
    ;; second time under M-SPC in a plain keymap (Doom's
    ;; doom-leader-alt-key): the override map by default, or the
    ;; caller's :keymaps, e.g. org-mode-map for the SPC m menu.
    (defun my/leader-keys--drop-states (args)
      "Return ARGS without its :states keyword and value."
      (let (out)
        (while args
          (if (eq (car args) :states)
              (setq args (cddr args))
            (push (pop args) out)))
        (nreverse out)))

    (defmacro my/leader-keys (&rest args)
      "Bind ARGS under SPC in evil states and under M-SPC everywhere."
      `(progn
         (my/leader-keys--evil ,@args)
         (general-define-key
          ,@(my/leader-keys--drop-states args)
          :keymaps 'override
          :prefix "M-SPC")))

    (my/leader-keys
      "h"  '(:keymap help-map   :which-key "help")
      "h K" '(general-describe-keybindings :which-key "Show configured keybindings")

      "/" '(my/search-project :which-key "Search project")

      "t"  '(:ignore t          :which-key "toggles")
      "tt" '(consult-theme :which-key "choose theme")
      ","  '(consult-project-buffer :which-key "Switch project buffer")
      "."  'find-file

      "f"   '(:ignore t                               :which-key "file")
      "fc"  '(editorconfig-find-current-editorconfig  :which-key "Open project editorconfig")
      "fd"  '(dired                                   :which-key "Find directory")
      ;; TODO "D"  '(my/delete-this-file                  :which-key "Delete this file")
      "fe"  '(my/find-file-in-emacsd                  :which-key "Find file in emacs.d")
      "fE"  '(my/browse-in-emacsd                     :which-key "Browse emacs.d")
      "ff"  '(find-file                               :which-key "Find file")
      "fF"  '(consult-find                             :which-key "Find file from here")
      ;; TODO (:when (modulep! :config literate)
      ;;  :desc "Open heading in literate config" "h" #'+literate/find-heading)
      "fl"  '(locate                                  :which-key "Locate file")
      "fp"  '(:ignore t                               :which-key "emacs config")
      "fpo" '(my/find-file-in-private-config          :which-key "Find file in private config")
      "fpt" '(org-babel-tangle                        :which-key "Tangle config file")
      ;; TODO "P"  '(my/open-private-config                :which-key "Browse private config")
      "fr"  '(consult-recent-file                      :which-key "Recent files")
      ;; TODO "R" '(my/move-this-file                     :which-key "Rename/move file")
      "fs"  '(basic-save-buffer                       :which-key "Save file")
      "fS"  '(write-file                              :which-key "Save file as...")
      ;; TODO "u" '(my/sudo-find-file                     :which-key "Sudo find file")
      ;; TODO "U" '(my/sudo-this-file                     :which-key "Sudo this file")
      "fy"  '(my/yank-buffer-path                     :which-key "Yank file path")
      "fY"  '(my/yank-buffer-path-relative-to-project :which-key "Yank file path from project")

      "b"  '(:ignore t           :which-key "buffer")
      ;; TODO "b-" '(doom/toggle-narrow-buffer          :which-key "Toggle narrowing")
      ;; TODO (:when (modulep! :ui workspaces)
      ;; TODO "bb" '(persp-switch-to-buffer               :which-key "Switch workspace buffer")
      ;; TODO "bB" '(switch-to-buffer                     :which-key "Switch buffer")
      ;; TODO "bI" '(+ibuffer/open-for-current-workspace :which-key "ibuffer workspace")
      ;; TODO (:unless (modulep! :ui workspaces)
      ;; TODO "bb" '(switch-to-buffer :which-key "Switch buffer")
      "bb" '(consult-buffer                      :which-key "Switch buffer")
      "bc" '(clone-indirect-buffer              :which-key "Clone buffer")
      "bC" '(clone-indirect-buffer-other-window :which-key "Clone buffer other window")
      "bd" '(kill-current-buffer                :which-key "Kill buffer")
      "bi" '(ibuffer                            :which-key "ibuffer")
      ;;"bK" TODO '(doom/kill-all-buffers              :which-key "Kill all buffers")
      "bl" '(evil-switch-to-windows-last-buffer :which-key "Switch to last buffer")
      "bm" '(bookmark-set                       :which-key "Set bookmark")
      "bM" '(bookmark-delete                    :which-key "Delete bookmark")
      "bn" '(next-buffer                        :which-key "Next buffer")
      "bN" '(evil-buffer-new                    :which-key "New empty buffer")
      ;; Use SPC pk (project-kill-buffers) to kill all project buffers
      "bp" '(previous-buffer                    :which-key "Previous buffer")
      "br" '(revert-buffer                      :which-key "Revert buffer")
      "bR" '(rename-buffer                      :which-key "Rename buffer")
      "bS" '(evil-write-all                     :which-key "Save all buffers")
      ;;"bu" TODO '(doom/sudo-save-buffer            :which-key "Save buffer as root")
      ;;"bx" TODO '(doom/open-scratch-buffer         :which-key "Pop up scratch buffer")
      ;;"bX" TODO '(doom/switch-to-scratch-buffer    :which-key "Switch to scratch buffer")
      "by" '(my/yank-buffer-contents            :which-key "Yank buffer")
      "bz" '(bury-buffer                        :which-key "Bury buffer")
      ;;"bZ" TODO '(doom/kill-buried-buffers           :which-key "Kill buried buffers")


      "c"  '(:ignore t                                 :which-key "code")
      ;;(:when (modulep! :tools lsp -eglot)
      "ca" '(lsp-execute-code-action                   :which-key "LSP Execute code action")
      "cd" '(lsp-ui-peek-find-definitions              :which-key "Peek definition")
      "cD" '(lsp-ui-peek-find-references               :which-key "Peek references")
      "co" '(lsp-organize-imports                      :which-key "LSP Organize imports")
      ;; OTOD "cl" '(+default/lsp-command-map                  :which-key "LSP")
      "cr" '(lsp-rename                                :which-key "LSP Rename")
      "cS" '(lsp-treemacs-symbols                      :which-key "Symbols")
      "cj" '(consult-lsp-symbols                       :which-key "Jump to symbol in current workspace")
      "cJ" '((lambda () (interactive) (consult-lsp-symbols t)) :which-key "Jump to symbol in any workspace")
      ;;(:when (modulep! :ui treemacs +lsp)
      "cX" '(lsp-treemacs-errors-list                :which-key "Errors list")
      "cy" '(lsp-treemacs-call-hierarchy             :which-key "Incoming call hierarchy")
      ;; TODO "cY" '((cmd!! #'lsp-treemacs-call-hierarchy t) :which-key "Outgoing call hierarchy")
      ;; TODO "cR" '((cmd!! #'lsp-treemacs-references t)     :which-key "References tree")
      ;;(:when (modulep! :tools lsp +eglot)
      ;; TODO "ca" '(eglot-code-actions :which-key "LSP Execute code action")
      ;; TODO "cr" '(eglot-rename :which-key "LSP Rename")
      ;; TODO "cj" '(eglot-find-declaration :which-key "LSP Find declaration")
      ;;(:when (modulep! :completion vertico)
      ;;"cj" '(consult-eglot-symbols :which-key "Jump to symbol in current workspace")
      "cc" '(compile                                 :which-key "Compile")
      "cC" '(recompile                               :which-key "Recompile")
      ;; TODO "ce" '(+eval/buffer-or-region                  :which-key "Evaluate buffer/region")
      ;; TODO "cE" '(+eval:replace-region                    :which-key "Evaluate & replace region")
      ;; TODO "cf" '(+format/region-or-buffer                :which-key "Format buffer/region")
      ;; TODO "ci" '(+lookup/implementations                 :which-key "Find implementations")
      ;; TODO "ck" '(+lookup/documentation                   :which-key "Jump to documentation")
      ;; TODO "cs" '(+eval/send-region-to-repl               :which-key "Send to repl")
      ;; TODO "ct" '(+lookup/type-definition                 :which-key "Find type definition")
      "cw" '(delete-trailing-whitespace              :which-key "Delete trailing whitespace")
      ;;"cW"   '(doom/delete-trailing-newlines           :which-key "Delete trailing newlines")
      ;;"cx"   '(+default/diagnostics                    :which-key "List errors")

      ;;; <leader> n --- notes
      "n"   '(:ignore t              :which-key "notes")
      "nr"  '(:ignore t              :which-key "roam")
      "nrn" '(org-roam-capture       :which-key "Capture to node")
      "nrf" '(org-roam-node-find     :which-key "Find node")
      "nri" '(org-roam-node-insert   :which-key "Insert node")
      "nrr" '(org-roam-buffer-toggle :which-key "Toggle roam buffer")
      "nf"  '(my/open-roam-dir       :which-key "Find file in notes")
      "ns"  '(my/org-roam-search     :which-key "Search notes")
      "na"  '(org-agenda             :which-key "Org agenda")
      "nl"  '(org-store-link         :which-key "Store link")
      "nm"  '(org-tags-view          :which-key "Tags search")
      "nn"  '(org-capture            :which-key "Org capture")
      "nN"  '(org-capture-goto-target :which-key "Goto capture")
      "nt"  '(org-todo-list          :which-key "Todo list")
      "nv"  '(org-search-view        :which-key "View search")

      ;;; <leader> p --- project
      "p"  '(:ignore t                                  :which-key "project")
      "p." '(project-dired                              :which-key "Browse project")
      "p!" '(project-shell-command                      :which-key "Run cmd in project root")
      "p&" '(project-async-shell-command                :which-key "Async cmd in project root")
      "pa" '(my/project-add-known-project               :which-key "Add new project")
      "pb" '(project-switch-to-buffer                   :which-key "Switch to project buffer")
      "pc" '(project-compile                            :which-key "Compile in project")
      "pC" '(recompile                                  :which-key "Repeat last command")
      "pd" '(project-forget-project                     :which-key "Remove known project")
      "pD" '(my/discover-projects                       :which-key "Discover projects in folder")
      "pf" '(project-find-file                          :which-key "Find file in project")
      "pk" '(project-kill-buffers                       :which-key "Kill project buffers")
      "po" '(find-sibling-file                          :which-key "Find sibling file")
      "pp" '(project-switch-project                     :which-key "Switch project")
      "pr" '(my/project-recentf                         :which-key "Find recent project files")
      "ps" '(my/project-save-buffers                    :which-key "Save project files")
      "pv"  '(:ignore t                                 :which-key "terminal")
      "pvt" '(ghostel-project                           :which-key "project terminal")
      "pvT" '(my/ghostel-project-new                    :which-key "new project terminal")
      "pv," '(ghostel-project-list-buffers              :which-key "list project terminals")
      "pv]" '(ghostel-project-next                      :which-key "next project terminal")
      "pv[" '(ghostel-project-previous                  :which-key "prev project terminal")

      ;;; <leader> q --- quit/session
      "q"  '(:ignore t                     :which-key "quit/session")
      ;; TODO "pd" '(+default/restart-server       :which-key "Restart emacs server")
      "qf" '(delete-frame                  :which-key "Delete frame")
      ;; TODO "pF" '(doom/kill-all-buffers         :which-key "Clear current frame")
      "qK" '(save-buffers-kill-emacs       :which-key "Kill Emacs (and daemon)")
      "qq" '(save-buffers-kill-terminal    :which-key "Quit Emacs")
      "qQ" '(evil-quit-all-with-error-code :which-key "Quit Emacs without saving")
      ;; TODO "qs" '(doom/quicksave-session        :which-key "Quick save current session")
      ;; TODO "ql" '(doom/quickload-session        :which-key "Restore last session")
      ;; TODO "qS" '(doom/save-session             :which-key "Save session to file")
      ;; TODO "qL" '(doom/load-session             :which-key "Restore session from file")
      ;; TODO "qr" '(doom/restart-and-restore      :which-key "Restart & restore Emacs")
      ;; TODO "qR" '(doom/restart)                 :which-key "Restart Emacs")

      "g"  '(:ignore t           :which-key "git")
      "gg" '(magit-status        :which-key "Magit status")
      "gG" '(magit-dispatch      :which-key "Magit dispatch")
      "gb" '(magit-blame         :which-key "Blame")
      "gB" '(magit-blame-quit    :which-key "Blame quit")
      "gc" '(magit-clone         :which-key "Clone")
      "gd" '(magit-diff-buffer-file :which-key "Diff file")
      "gD" '(magit-diff          :which-key "Diff")
      "gf" '(magit-fetch         :which-key "Fetch")
      "gF" '(magit-pull          :which-key "Pull")
      "gl" '(magit-log-buffer-file :which-key "Log file")
      "gL" '(magit-log           :which-key "Log")
      "gp" '(magit-push          :which-key "Push")
      "gr" '(magit-rebase        :which-key "Rebase")
      "gs" '(magit-stage-file    :which-key "Stage file")
      "gS" '(magit-stash         :which-key "Stash")
      "gu" '(magit-unstage-file  :which-key "Unstage file")

      "o"  '(:ignore t                        :which-key "open")
      "ot" '(ghostel                          :which-key "toggle terminal")
      "oT" '(my/ghostel-new                   :which-key "new terminal")
      "ob" '(ghostel-list-buffers             :which-key "list terminals")
      "on" '(ghostel-next                     :which-key "next terminal")
      "op" '(ghostel-previous                 :which-key "previous terminal")
      "ok" '(kubernetes-overview              :which-key "Kubernetes")
      "o-" '(dired-jump                       :which-key "Dired")

      ;; agent-shell (AI assistant)
      "a"  '(:ignore t                        :which-key "AI")
      "aa" '(agent-shell                      :which-key "Agent (DWIM)")
      "ac" '(agent-shell-anthropic-start-claude-code :which-key "New Claude shell")
      "an" '(agent-shell-new-shell            :which-key "New shell (pick agent)")
      "at" '(agent-shell-toggle               :which-key "Toggle window")
      "ab" '(agent-shell-switch-buffer        :which-key "Switch shell buffer")
      "ap" '(agent-shell-prompt-compose       :which-key "Compose prompt")
      "ai" '(agent-shell-interrupt            :which-key "Interrupt")
      "af" '(agent-shell-fork                 :which-key "Fork session")
      "ar" '(agent-shell-resume-session       :which-key "Resume session")

      "as"  '(:ignore t                       :which-key "send")
      "asr" '(agent-shell-send-region                 :which-key "Region")
      "asf" '(agent-shell-send-file                   :which-key "This file")
      "asF" '(agent-shell-send-other-file             :which-key "Other file...")
      "ass" '(agent-shell-send-screenshot             :which-key "Screenshot")
      "asy" '(agent-shell-send-clipboard-image        :which-key "Clipboard image")
      "aso" '(agent-shell-insert-shell-command-output :which-key "Shell command output")

      "am"  '(:ignore t                       :which-key "session")
      "amm" '(agent-shell-set-session-model         :which-key "Model")
      "amo" '(agent-shell-set-session-mode          :which-key "Mode")
      "amc" '(agent-shell-cycle-session-mode        :which-key "Cycle mode")
      "amt" '(agent-shell-set-session-thought-level :which-key "Thought level")

      "u"  '(vundo                            :which-key "undo tree")
      "w" '(:keymap evil-window-map :which-key "windows")))
      
(use-package evil
  :ensure t
  :init
  (setq evil-want-integration t)
  (setq evil-want-keybinding nil)
  (setq evil-want-C-u-scroll t)
  (setq evil-want-C-i-jump nil)
  (setq evil-symbol-word-search t)
    :config
    (evil-mode 1)
    (define-key evil-insert-state-map (kbd "C-g") 'evil-normal-state)
    (define-key evil-insert-state-map (kbd "C-h") 'evil-delete-backward-char-and-join)

    ;; Use visual line motions even outside of visual-line-mode buffers
    (evil-global-set-key 'motion "j" 'evil-next-visual-line)
    (evil-global-set-key 'motion "k" 'evil-previous-visual-line)

    (evil-set-initial-state 'messages-buffer-mode 'normal)
    (evil-set-initial-state 'dashboard-mode 'normal))

;; Trial run of plain Emacs keybindings: turn evil off (or back on) in every
;; buffer without touching the config. evil and evil-collection bindings
;; only apply while `evil-mode' is on, so with it off every mode behaves as
;; stock Emacs. Bound in the global map so it works in both modes.
(defun my/toggle-evil ()
  "Turn `evil-mode' on or off in all buffers."
  (interactive)
  (evil-mode (if evil-mode -1 1))
  (message "evil-mode %s" (if evil-mode "on" "off")))

(keymap-global-set "C-c t e" #'my/toggle-evil)

  (use-package evil-collection
    :after evil
    :config
    (evil-collection-init))

  ;; evil-surround — port of vim-surround
  ;; Operators (normal mode):
  ;;   ys <motion> <char>  — add surrounding     e.g. ysiw"  → wrap word in "
  ;;   cs <old> <new>      — change surrounding  e.g. cs"'   → " to '
  ;;   ds <char>           — delete surrounding  e.g. ds(    → remove parens
  ;; Visual mode:
  ;;   S <char>            — surround selection   e.g. viw S" → wrap word in "
  ;; Examples:
  ;;   ysiw)  → wrap word in ()        ysiw(  → wrap word in ( ) with spaces
  ;;   cs"t   → change " to <tag>      dst    → delete surrounding tag
  ;;   yss]   → surround entire line in []
  (use-package evil-surround
    :after evil
    :config (global-evil-surround-mode 1))

  ;; evil-matchit — enhanced % matching
  ;; Extends % to jump between:
  ;;   - HTML/JSX tags: <div> ↔ </div>
  ;;   - Block delimiters: if ↔ else ↔ end, do ↔ end, { ↔ }
  ;;   - LaTeX: \begin{} ↔ \end{}
  (use-package evil-matchit
    :after evil
    :config
    (global-evil-matchit-mode 1)
    ;; Register evil-matchit plugins for tree-sitter modes
    (evilmi-load-plugin-rules '(python-ts-mode) '(python))
    (evilmi-load-plugin-rules '(tsx-ts-mode) '(javascript html))
    (evilmi-load-plugin-rules '(typescript-ts-mode) '(javascript))
    (evilmi-load-plugin-rules '(js-ts-mode) '(javascript))
    (evilmi-load-plugin-rules '(bash-ts-mode) '(sh))
    (evilmi-load-plugin-rules '(c-ts-mode c++-ts-mode) '(c)))

;; evil-textobj-tree-sitter — structural text objects via tree-sitter
;; Operators: d = delete, c = change, y = yank, v = visual select
;; Scope:     i = inner (contents only), a = around (including boundaries)
;; Usage:     operator + scope + text object (e.g. daf = delete around function)
;;   f — function    e.g. daf (delete function), cif (change function body)
;;   a — parameter   e.g. daa (delete argument), cia (change inner argument)
;;   c — class       e.g. dac (delete class), cic (change class body)
(use-package evil-textobj-tree-sitter
  :after evil
  :config
  (define-key evil-outer-text-objects-map "f"
    (evil-textobj-tree-sitter-get-textobj "function.outer"))
  (define-key evil-inner-text-objects-map "f"
    (evil-textobj-tree-sitter-get-textobj "function.inner"))
  (define-key evil-outer-text-objects-map "a"
    (evil-textobj-tree-sitter-get-textobj "parameter.outer"))
  (define-key evil-inner-text-objects-map "a"
    (evil-textobj-tree-sitter-get-textobj "parameter.inner"))
  (define-key evil-outer-text-objects-map "c"
    (evil-textobj-tree-sitter-get-textobj "class.outer"))
  (define-key evil-inner-text-objects-map "c"
    (evil-textobj-tree-sitter-get-textobj "class.inner")))

(use-package avy
  :defer t
  :custom
  (avy-all-windows t)
  (avy-background t)
  (avy-timeout-seconds 0.3))

(my/leader-keys
  "j"  '(:ignore t :which-key "jump")
  "jj" '(avy-goto-char-2 :which-key "jump to char")
  "jl" '(avy-goto-line :which-key "jump to line")
  "jw" '(avy-goto-word-1 :which-key "jump to word"))

(my/leader-keys
  "s"  '(:ignore t :which-key "search")
  "ss" '(consult-line :which-key "search buffer")
  "sd" '(my/search-current-dir :which-key "search current dir")
  "sD" '(my/search-dir :which-key "search in chosen dir")
  "si" '(consult-imenu :which-key "jump to symbol")
  "sl" '(consult-locate :which-key "locate file"))

(setq ns-alternate-modifier 'meta)       ; left Option = Meta
(setq ns-right-alternate-modifier 'left) ; right Option = same as left (Meta)

;; Ergonomic window navigation with C-M-h/j/k/l (Ctrl+Option + vim keys)
;; With evil on: :keymaps 'override + :states beats evil's state maps.
(general-define-key
 :keymaps 'override
 :states '(normal insert visual emacs motion)
 "C-M-h" 'windmove-left
 "C-M-j" 'windmove-down
 "C-M-k" 'windmove-up
 "C-M-l" 'windmove-right)

;; With evil off: `bind-keys*' puts them in `override-global-map', which
;; beats major- and minor-mode maps.
(bind-keys*
 ("C-M-h" . windmove-left)
 ("C-M-j" . windmove-down)
 ("C-M-k" . windmove-up)
 ("C-M-l" . windmove-right))

(use-package vundo
  :defer t
  :config
  (evil-define-key 'normal vundo-mode-map
    "h" #'vundo-backward
    "l" #'vundo-forward
    "j" #'vundo-next
    "k" #'vundo-previous
    "q" #'vundo-quit
    (kbd "RET") #'vundo-confirm
    "d" #'vundo-diff
    "m" #'vundo-diff-mark
    "u" #'vundo-diff-unmark
    "a" #'vundo-stem-root
    "e" #'vundo-stem-end
    "w" #'vundo-next-root
    "b" #'vundo-stem-root
    "r" #'vundo-goto-next-saved
    "s" #'vundo-goto-last-saved
    (kbd "C-c C-s") #'vundo-save)
  :custom
  (vundo-glyph-alist vundo-unicode-symbols)
  (vundo-compact-display t))

(use-package doom-themes
  :ensure t
  :init 
  (load-theme 'doom-one t)
  :config
  ;; Global settings (defaults)
  (setq doom-themes-enable-bold t    ; if nil, bold is universally disabled
        doom-themes-enable-italic t) ; if nil, italics is universally disabled

  ;; Enable flashing mode-line on errors
  (doom-themes-visual-bell-config)
  ;; Enable custom neotree theme (nerd-icons must be installed!)
  (doom-themes-neotree-config)
  ;; or for treemacs users
  (setq doom-themes-treemacs-theme "doom-atom") ; use "doom-colors" for less minimal icon theme
  (doom-themes-treemacs-config)
  ;; Corrects (and improve) org-mode's native fontification.
  (doom-themes-org-config))

(use-package nerd-icons
  :if (display-graphic-p)
  :custom
  ;; The Nerd Font you want to use in GUI
  ;; "Symbols Nerd Font Mono" is the default and is recommended
  ;; but you can use any other Nerd Font if you want
  (nerd-icons-font-family "Symbols Nerd Font Mono"))

(use-package doom-modeline
  :init (doom-modeline-mode 1)
  :custom ((doom-modeline-height 15)))

(use-package which-key
  :defer 0
  :diminish which-key-mode
  :config
  (setq which-key-idle-delay 0.4)
  (which-key-mode)
  ;; Name global C-c prefixes so they don't show as "+prefix"
  (which-key-add-key-based-replacements
    "C-c p" "project"
    "C-c t" "toggles"
    "C-c n" "org-roam"))

;; Vertico — vertical completion UI
(use-package vertico
  :init (vertico-mode)
  :bind (:map vertico-map
         ("C-j" . vertico-next)
         ("C-k" . vertico-previous)
         ("C-l" . vertico-insert)
         ("TAB" . vertico-insert))
  :custom
  (vertico-cycle t))

;; Directory navigation: RET enters directory, DEL goes up
(use-package vertico-directory
  :after vertico
  :ensure nil
  :bind (:map vertico-map
         ("RET" . vertico-directory-enter)
         ("DEL" . vertico-directory-delete-char)
         ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Recall last completion session with M-r
(use-package vertico-repeat
  :after vertico
  :ensure nil
  :bind ("M-r" . vertico-repeat)
  :hook (minibuffer-setup . vertico-repeat-save))

;; Orderless — space-separated fuzzy matching (tokens match in any order)
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))

;; Marginalia — rich annotations in the minibuffer (docstrings, file sizes, etc.)
(use-package marginalia
  :bind (:map minibuffer-local-map
         ("M-A" . marginalia-cycle))
  :init (marginalia-mode))

;; Consult — search and navigation commands (replaces counsel/swiper)
;; Bindings follow the consult README: consult versions sit on the stock
;; Emacs keys, and C-s / C-r stay isearch.
(use-package consult
  :bind (;; C-x bindings
         ("C-x b"   . consult-buffer)               ; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window)  ; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)   ; orig. switch-to-buffer-other-frame
         ("C-x p b" . consult-project-buffer)       ; orig. project-switch-to-buffer
         ;; M-g bindings (goto-map)
         ("M-g g"   . consult-goto-line)            ; orig. goto-line
         ("M-g M-g" . consult-goto-line)            ; orig. goto-line
         ("M-g i"   . consult-imenu)                ; orig. imenu
         ;; M-s bindings (search-map)
         ("M-s l"   . consult-line)
         ("M-s r"   . consult-ripgrep)
         ("M-s d"   . consult-find)
         :map minibuffer-local-map
         ("C-r" . consult-history))
  :custom
  (consult-narrow-key "<")
  :config
  ;; Use consult for xref
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Show project buffers by their project-RELATIVE PATH (e.g. src/api/index.ts)
  ;; instead of the bare buffer name (index.ts, index.ts<2>, ...).
  ;;
  ;; WHY: `consult-project-buffer' (SPC , / SPC bb) draws from two sources —
  ;; open buffers and recent files. The recent-file source already shows the
  ;; relative path, but the buffer source shows just the buffer name, so the
  ;; list reads inconsistently and you can't fuzzy-match by directory the way
  ;; `project-find-file' (SPC pf) lets you. Showing the relative path fixes
  ;; both: consistent labels, and orderless can narrow on any path segment
  ;; (type a directory name first, just like SPC pf).
  ;;
  ;; HOW: consult buffer candidates are (DISPLAY . BUFFER) pairs; the BUFFER is
  ;; carried as a text property, so only the DISPLAY string matters here —
  ;; switching and preview keep working untouched. We just relabel file-visiting
  ;; buffers with their path relative to the project root; non-file buffers
  ;; (magit, vterm, dired, ...) keep their buffer name.
  (defun my/consult--project-buffer-items ()
    "Project buffers labelled by project-relative path for `consult-buffer'."
    (when-let* ((root (consult--project-root)))
      (consult--buffer-query
       :sort 'visibility
       :directory root
       :as (lambda (buf)
             (let ((file (buffer-file-name buf)))
               (cons (if (and file (string-prefix-p root (expand-file-name file)))
                         (file-relative-name (expand-file-name file) root)
                       (buffer-name buf))
                     buf))))))

  (defvar my/consult-source-project-buffer
    `( :name     "Project Buffer"
       :narrow   ?b
       :category buffer
       :face     consult-buffer
       :history  buffer-name-history
       :state    ,#'consult--buffer-state
       :enabled  ,(lambda () consult-project-function)
       :items    ,#'my/consult--project-buffer-items)
    "Like `consult-source-project-buffer' but labelled by relative path.")

  ;; Same idea for the GLOBAL `consult-buffer' (SPC bB), which lists buffers
  ;; from everywhere — not just the current project. There a project-relative
  ;; path is meaningless, so file buffers are labelled by their full path
  ;; (home shortened to ~/, like `my/yank-buffer-path'); drop
  ;; `abbreviate-file-name' if you want the literal /Users/... form.
  (defun my/consult--buffer-items ()
    "All buffers labelled by absolute file path for `consult-buffer'."
    (consult--buffer-query
     :sort 'visibility
     :as (lambda (buf)
           (let ((file (buffer-file-name buf)))
             (cons (if file (abbreviate-file-name file) (buffer-name buf))
                   buf)))))

  (defvar my/consult-source-buffer
    `( :name     "Buffer"
       :narrow   ?b
       :category buffer
       :face     consult-buffer
       :history  buffer-name-history
       :state    ,#'consult--buffer-state
       :default  t
       :items    ,#'my/consult--buffer-items)
    "Like `consult-source-buffer' but labelled by absolute file path.")

  ;; Swap our sources in by substituting the one symbol in place — this keeps
  ;; every other stock source (and any the installed consult version adds)
  ;; untouched, and is a no-op if it has already run.
  (setq consult-project-buffer-sources
        (cl-substitute 'my/consult-source-project-buffer
                       'consult-source-project-buffer
                       consult-project-buffer-sources)
        consult-buffer-sources
        (cl-substitute 'my/consult-source-buffer
                       'consult-source-buffer
                       consult-buffer-sources)))

;; Embark — contextual actions (C-.) and export to grep buffer (C-c C-o)
(use-package embark
  :bind (("C-." . embark-act)
         ("C-c C-o" . embark-export)
         ("C-h B" . embark-bindings))
  :config
  (setq prefix-help-command #'embark-prefix-help-command))

(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

;; Icons in completion candidates
(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

;; LSP symbol search via consult (replaces lsp-ivy)
(use-package consult-lsp
  :after (consult lsp-mode)
  :commands (consult-lsp-symbols consult-lsp-diagnostics))

;; consult-dir — jump to a directory from inside a FILE-NAME prompt.
;;
;; HOW IT ACTUALLY WORKS (don't be misled):
;;   consult-dir does NOT change default-directory or re-run a command. It only
;;   INSERTS the chosen directory into the minibuffer text, relying on Emacs'
;;   find-file "shadow" trick — inserting /an/absolute/path makes the text
;;   before it inactive (greyed). So it works in file-name prompts but NOT in
;;   consult-ripgrep, where the path just lands in the search string (you'd see
;;   #dir#query and get no matches). For ripgrep, use `my/search-dir' instead.
;;
;; USAGE (file-name prompts only — find-file / SPC . / C-x C-f):
;;   C-x C-d → pick a dir. You'll see the NEW path with the OLD one shadowed
;;     (greyed) before it; that's expected — RET uses the new (active) path.
;;     Toggle this with `consult-dir-shadow-filenames' (nil = replace instead).
;;   C-x C-j → jump straight to a file in a recent/project/bookmark directory.
;;   The picker offers (type < to narrow by source): recent dirs (recentf),
;;     project.el roots, bookmarked dirs, or any path you type. Control chords
;;     only — no Meta key, so it never clashes with aerospace.
(use-package consult-dir
  :bind (("C-x C-d" . consult-dir)
         :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package wgrep
  :defer t
  :custom
  (wgrep-auto-save-buffer t)
  (wgrep-change-readonly-file t))

;; Better formatted help documentation
(use-package helpful
  :commands (helpful-callable helpful-variable helpful-command helpful-key)
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))

(use-package hydra
  :defer t)

(defhydra hydra-text-scale (:timeout 4)
  ("j" text-scale-increase "in")
  ("k" text-scale-decrease "out")
  ("f" nil "finished" :exit t))

(my/leader-keys
  "ts" '(hydra-text-scale/body :which-key "scale text"))

(use-package colorful-mode
  :init
  (colorful-mode))
(use-package rainbow-mode)

(defvar my/org-roam-dir (expand-file-name "~/Workspace/org/roam")
  "Folder holding the org-roam notes.")

(defun my/org-font-setup ()
  ;; Replace list hyphen with dot
  (font-lock-add-keywords 'org-mode
                          '(("^ *\\([-]\\) "
                             (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.0)
                  (org-level-6 . 1.0)
                  (org-level-7 . 1.0)
                  (org-level-8 . 1.0)))
    (set-face-attribute (car face) nil :font "Cantarell" :weight 'regular :height (cdr face)))

  ;; Ensure that anything that should be fixed-pitch in Org files appears that way
  (set-face-attribute 'org-block nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch)
  ;; Critical: org-indent face must be fixed-pitch for proper alignment with variable-pitch-mode
  ;; The face is defined in org-indent.el, which isn't loaded until org-indent-mode first runs
  (require 'org-indent)
  (set-face-attribute 'org-indent nil :inherit '(org-hide fixed-pitch)))

(defun my/org-mode-setup ()
  (org-indent-mode)
  (variable-pitch-mode 1)
  (visual-line-mode 1)
  (text-scale-set 1))

(use-package org
  :commands (org-capture org-agenda)
  :hook (org-mode . my/org-mode-setup)
  ;; Global keys suggested by the Org manual
  :bind (("C-c a" . org-agenda)
         ("C-c c" . org-capture))
  :config
  (setq org-ellipsis " ▾")

  ;; Indentation settings
  (setq org-indent-indentation-per-level 2)  ; heading indentation in org-indent-mode
  (setq org-list-indent-offset 2)            ; extra indent for list items (2 + default 2 = 4)
  (setq org-adapt-indentation t)             ; indent content to align with heading level

  ;; Single-key commands when the cursor is on a heading's first star:
  ;; t state, a archive, w refile, : tags, n/p move, ? for the full list
  (setq org-use-speed-commands t)

  (setq org-log-done 'time)
  (setq org-log-into-drawer t)

  (setq org-agenda-files
        '("~/Workspace/org/Tasks.org"))

  ;; PROJ: an epic whose subtasks are the TODOs under it
  ;; NEXT: the one step to do now in a project
  ;; WAIT: blocked on someone or something else
  (setq org-todo-keywords
    '((sequence "PROJ(p)" "TODO(t)" "NEXT(n)" "WAIT(w)" "|" "DONE(d)" "CANCELLED(c)")))

  ;; Roam notes with open tasks (see Task Dashboard). For a note with
  ;; no tasks yet, use org-roam-refile (SPC m m r) instead.
  (setq org-refile-targets
    '((my/org-roam-task-files :maxlevel . 2)
      ("~/Workspace/org/Tasks.org" :maxlevel . 1)))
  ;; Offer "file.org/" itself as a target, to refile to a note's top level
  (setq org-refile-use-outline-path 'file)
  (setq org-outline-path-complete-in-steps nil)

  ;; Save Org buffers after refiling!
  (advice-add 'org-refile :after 'org-save-all-org-buffers)

  (setq org-tag-alist
    '((:startgroup)
       ; Put mutually exclusive tags here
       (:endgroup)
       ("@errand" . ?E)
       ("@home" . ?H)
       ("@work" . ?W)
       ("agenda" . ?a)
       ("planning" . ?p)
       ("publish" . ?P)
       ("batch" . ?b)
       ("note" . ?n)
       ("idea" . ?i)))

  (setq org-capture-templates
    `(("t" "Tasks / Projects")
      ("tt" "Task" entry (file "~/Workspace/org/Tasks.org")
           "* TODO %?\n  %U\n  %a\n  %i" :empty-lines 1)

      ("j" "Journal Entries")
      ("jj" "Journal" entry
           (file+olp+datetree "~/Workspace/org/Journal.org")
           "\n* %<%I:%M %p> - Journal :journal:\n\n%?\n\n"
           ;; ,(dw/read-file-as-string "~/Notes/Templates/Daily.org")
           :clock-in :clock-resume
           :empty-lines 1)
      ("jm" "Meeting" entry
           (file+olp+datetree "~/Workspace/org/Journal.org")
           "* %<%I:%M %p> - %a :meetings:\n\n%?\n\n"
           :clock-in :clock-resume
           :empty-lines 1)

      ("w" "Workflows")
      ("we" "Checking Email" entry (file+olp+datetree "~/Workspace/org/Journal.org")
           "* Checking Email :email:\n\n%?" :clock-in :clock-resume :empty-lines 1)

      ("m" "Metrics Capture")
      ("mw" "Weight" table-line (file+headline "~/Workspace/org/Metrics.org" "Weight")
       "| %U | %^{Weight} | %^{Notes} |" :kill-buffer t)))

  (defun my/org-capture-journal ()
    "Capture a new journal entry."
    (interactive)
    (org-capture nil "jj"))

  (define-key global-map (kbd "C-c j") #'my/org-capture-journal)

  (my/org-font-setup))

(defun my/org-open-keywords ()
  "Return the not-done keywords of `org-todo-keywords', without key hints."
  (let (keywords)
    (dolist (sequence org-todo-keywords)
      (catch 'done
        (dolist (keyword (cdr sequence))
          (when (equal keyword "|") (throw 'done nil))
          (push (replace-regexp-in-string "(.*" "" keyword) keywords))))
    (nreverse keywords)))

(defun my/org-roam-task-files ()
  "Return the roam files that have a heading with an open keyword."
  (let ((default-directory my/org-roam-dir))
    (mapcar #'expand-file-name
            (process-lines-ignore-status
             "rg" "--files-with-matches" "--no-messages" "--glob" "*.org"
             "--regexp" (format "^\\*+ (%s)( |$)"
                                (string-join (my/org-open-keywords) "|"))))))

(defun my/org-agenda-update-files (&rest _)
  "Set `org-agenda-files' to Tasks.org plus the roam notes with tasks."
  ;; org-agenda may not be loaded yet, so the variable can be unbound
  (unless (bound-and-true-p org-agenda-multi)
    (setq org-agenda-files
          (cons (expand-file-name "~/Workspace/org/Tasks.org")
                (my/org-roam-task-files)))))

(dolist (command '(org-agenda org-agenda-redo org-todo-list
                   org-tags-view org-search-view consult-org-agenda))
  (advice-add command :before #'my/org-agenda-update-files))

(defun my/org-agenda-title ()
  "Return the current buffer's #+title, falling back to its category."
  (truncate-string-to-width
   (or (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))
       (org-get-category))
   18 nil nil "…"))

(defun my/org-task-project ()
  "Return the project of the entry at point.
That is the nearest PROJ heading at or above point, prefixed with the
file's title, or just the file's title when there is no PROJ heading."
  (let ((title (cadr (assoc "TITLE" (org-collect-keywords '("TITLE")))))
        (proj nil)
        (more t))
    (save-excursion
      (org-back-to-heading t)
      (while (and more (not proj))
        (if (equal (org-get-todo-state) "PROJ")
            (setq proj (org-get-heading t t t t))
          (setq more (org-up-heading-safe)))))
    (string-join (delq nil (list (or title (org-get-category)) proj)) " / ")))

(defun my/org-super-agenda-project (item)
  "Return the project of agenda ITEM, for org-super-agenda's :auto-map."
  (when-let ((marker (get-text-property 0 'org-marker item)))
    (with-current-buffer (marker-buffer marker)
      (org-with-wide-buffer
       (goto-char marker)
       (my/org-task-project)))))

(use-package org-super-agenda
  :after org-agenda
  :config
  (org-super-agenda-mode))

(setq org-agenda-prefix-format
      '((agenda . " %i %-12:c%?-12t% s")
        (todo   . " %i %-20(my/org-agenda-title)")
        (tags   . " %i %-20(my/org-agenda-title)")
        (search . " %i %-12:c")))

(setq org-stuck-projects
      '("TODO=\"PROJ\"" ("NEXT" "WAIT") nil ""))

(setq org-agenda-custom-commands
      '(("d" "Dashboard"
         ((alltodo ""
                   ((org-agenda-overriding-header "Tasks")
                    (org-super-agenda-groups
                     '((:discard (:file-path "/Tasks\\.org\\'"))
                       (:name "Next" :todo "NEXT")
                       (:name "Waiting" :todo "WAIT")
                       (:auto-map my/org-super-agenda-project)))))
          (stuck ""
                 ((org-agenda-overriding-header "Stuck projects")))
          (alltodo ""
                   ((org-agenda-files '("~/Workspace/org/Tasks.org"))
                    (org-agenda-overriding-header "Inbox")))))))

;; Helper function to remove link while keeping description
(defun my/org-remove-link ()
  "Remove link at point, keeping description."
  (interactive)
  (let ((elem (org-element-context)))
    (when (eq (car elem) 'link)
      (let* ((contents-begin (org-element-property :contents-begin elem))
             (contents-end (org-element-property :contents-end elem))
             (link-begin (org-element-property :begin elem))
             (link-end (org-element-property :end elem)))
        (if (and contents-begin contents-end)
            (let ((desc (buffer-substring contents-begin contents-end)))
              (delete-region link-begin link-end)
              (insert desc))
          (delete-region link-begin link-end))))))

;; Org-mode local leader keybindings
(with-eval-after-load 'org
  (my/leader-keys
    :keymaps 'org-mode-map
    :states '(normal visual motion)
    ;; Single-key bindings
    "m"   '(:ignore t                        :which-key "local leader")
    "m #" '(org-update-statistics-cookies    :which-key "Update statistics")
    "m '" '(org-edit-special                 :which-key "Edit src block")
    "m *" '(org-ctrl-c-star                  :which-key "Toggle heading")
    "m -" '(org-ctrl-c-minus                 :which-key "Toggle list type")
    "m ," '(org-switchb                      :which-key "Switch org buffer")
    "m ." '(consult-org-heading              :which-key "Jump to heading")
    "m A" '(org-archive-subtree-default      :which-key "Archive subtree")
    "m e" '(org-export-dispatch              :which-key "Export")
    "m f" '(org-footnote-action              :which-key "Footnote")
    "m h" '(org-toggle-heading               :which-key "Toggle heading")
    "m i" '(org-toggle-item                  :which-key "Toggle item")
    "m I" '(org-id-get-create                :which-key "Create ID")
    "m k" '(org-babel-remove-result          :which-key "Remove result")
    "m n" '(org-store-link                   :which-key "Store link")
    "m o" '(org-set-property                 :which-key "Set property")
    "m q" '(org-set-tags-command             :which-key "Set tags")
    "m t" '(org-todo                         :which-key "Cycle TODO")
    "m T" '(org-todo-list                    :which-key "TODO list")
    "m x" '(org-toggle-checkbox              :which-key "Toggle checkbox")

    ;; Attachments (m a)
    "m a"  '(:ignore t                       :which-key "attachments")
    "m a a" '(org-attach                     :which-key "Attach")
    "m a c" '(org-download-screenshot        :which-key "Screenshot")
    "m a d" '(org-attach-delete-one          :which-key "Delete one")
    "m a D" '(org-attach-delete-all          :which-key "Delete all")
    "m a n" '(org-attach-new                 :which-key "New")
    "m a o" '(org-attach-open                :which-key "Open")
    "m a O" '(org-attach-open-in-emacs       :which-key "Open in Emacs")
    "m a p" '(org-download-clipboard         :which-key "Paste from clipboard")
    "m a P" '(org-download-yank              :which-key "Yank")
    "m a r" '(org-attach-reveal              :which-key "Reveal")
    "m a R" '(org-attach-reveal-in-emacs     :which-key "Reveal in Emacs")
    "m a u" '(org-attach-url                 :which-key "URL")
    "m a s" '(org-attach-set-directory       :which-key "Set directory")
    "m a S" '(org-attach-sync                :which-key "Sync")

    ;; Tables (m b)
    "m b"   '(:ignore t                      :which-key "tables")
    "m b -" '(org-table-insert-hline         :which-key "Insert hline")
    "m b a" '(org-table-align                :which-key "Align")
    "m b b" '(org-table-blank-field          :which-key "Blank field")
    "m b c" '(org-table-create-or-convert-from-region :which-key "Create")
    "m b e" '(org-table-edit-field           :which-key "Edit field")
    "m b f" '(org-table-edit-formulas        :which-key "Edit formulas")
    "m b h" '(org-table-field-info           :which-key "Field info")
    "m b p" '(org-plot/gnuplot               :which-key "Plot")
    "m b s" '(org-table-sort-lines           :which-key "Sort")
    "m b r" '(org-table-recalculate          :which-key "Recalculate")
    "m b R" '(org-table-recalculate-buffer-tables :which-key "Recalculate all")
    ;; Table delete (m b d)
    "m b d"  '(:ignore t                     :which-key "delete")
    "m b d c" '(org-table-delete-column      :which-key "Delete column")
    "m b d r" '(org-table-kill-row           :which-key "Delete row")
    ;; Table insert (m b i)
    "m b i"  '(:ignore t                     :which-key "insert")
    "m b i c" '(org-table-insert-column      :which-key "Insert column")
    "m b i h" '(org-table-insert-hline       :which-key "Insert hline")
    "m b i r" '(org-table-insert-row         :which-key "Insert row")
    "m b i H" '(org-table-hline-and-move     :which-key "Hline and move")
    ;; Table toggle (m b t)
    "m b t"  '(:ignore t                     :which-key "toggle")
    "m b t f" '(org-table-toggle-formula-debugger :which-key "Formula debugger")
    "m b t o" '(org-table-toggle-coordinate-overlays :which-key "Coordinate overlays")

    ;; Clock (m c)
    "m c"   '(:ignore t                      :which-key "clock")
    "m c c" '(org-clock-cancel               :which-key "Cancel")
    "m c d" '(org-clock-mark-default-task    :which-key "Mark default")
    "m c e" '(org-clock-modify-effort-estimate :which-key "Modify effort")
    "m c E" '(org-set-effort                 :which-key "Set effort")
    "m c g" '(org-clock-goto                 :which-key "Goto")
    "m c i" '(org-clock-in                   :which-key "Clock in")
    "m c I" '(org-clock-in-last              :which-key "Clock in last")
    "m c o" '(org-clock-out                  :which-key "Clock out")
    "m c r" '(org-resolve-clocks             :which-key "Resolve")
    "m c R" '(org-clock-report               :which-key "Report")
    "m c t" '(org-evaluate-time-range        :which-key "Eval time range")
    "m c =" '(org-clock-timestamps-up        :which-key "Timestamps up")
    "m c -" '(org-clock-timestamps-down      :which-key "Timestamps down")

    ;; Date/Deadline (m d)
    "m d"   '(:ignore t                      :which-key "date/deadline")
    "m d d" '(org-deadline                   :which-key "Deadline")
    "m d s" '(org-schedule                   :which-key "Schedule")
    "m d t" '(org-time-stamp                 :which-key "Timestamp")
    "m d T" '(org-time-stamp-inactive        :which-key "Timestamp inactive")

    ;; Goto (m g)
    "m g"   '(:ignore t                      :which-key "goto")
    "m g g" '(consult-org-heading             :which-key "Goto heading")
    "m g G" '(consult-org-agenda             :which-key "Goto all")
    "m g c" '(org-clock-goto                 :which-key "Clock goto")
    "m g i" '(org-id-goto                    :which-key "ID goto")
    "m g r" '(org-refile-goto-last-stored    :which-key "Refile goto last")
    "m g x" '(org-capture-goto-last-stored   :which-key "Capture goto last")

    ;; Links (m l)
    "m l"   '(:ignore t                      :which-key "links")
    "m l c" '(org-cliplink                   :which-key "Cliplink")
    "m l d" '(my/org-remove-link             :which-key "Remove link")
    "m l i" '(org-id-store-link              :which-key "ID store link")
    "m l l" '(org-insert-link                :which-key "Insert link")
    "m l L" '(org-insert-all-links           :which-key "Insert all links")
    "m l s" '(org-store-link                 :which-key "Store link")
    "m l S" '(org-insert-last-stored-link    :which-key "Insert last stored")
    "m l t" '(org-toggle-link-display        :which-key "Toggle display")

    ;; Publish (m P)
    "m P"   '(:ignore t                      :which-key "publish")
    "m P a" '(org-publish-all                :which-key "Publish all")
    "m P f" '(org-publish-current-file       :which-key "Publish file")
    "m P p" '(org-publish                    :which-key "Publish")
    "m P P" '(org-publish-current-project    :which-key "Publish project")
    "m P s" '(org-publish-sitemap            :which-key "Publish sitemap")

    ;; Refile (m r)
    "m r"   '(:ignore t                      :which-key "refile")
    "m r r" '(org-refile                     :which-key "Refile")
    "m r R" '(org-refile-reverse             :which-key "Refile reverse")

    ;; Subtree (m s)
    "m s"   '(:ignore t                      :which-key "subtree")
    "m s a" '(org-toggle-archive-tag         :which-key "Toggle archive tag")
    "m s b" '(org-tree-to-indirect-buffer    :which-key "Indirect buffer")
    "m s c" '(org-clone-subtree-with-time-shift :which-key "Clone with time shift")
    "m s d" '(org-cut-subtree                :which-key "Cut subtree")
    "m s h" '(org-promote-subtree            :which-key "Promote")
    "m s j" '(org-move-subtree-down          :which-key "Move down")
    "m s k" '(org-move-subtree-up            :which-key "Move up")
    "m s l" '(org-demote-subtree             :which-key "Demote")
    "m s n" '(org-narrow-to-subtree          :which-key "Narrow")
    "m s r" '(org-refile                     :which-key "Refile")
    "m s s" '(org-sparse-tree                :which-key "Sparse tree")
    "m s A" '(org-archive-subtree            :which-key "Archive subtree")
    "m s N" '(widen                          :which-key "Widen")
    "m s S" '(org-sort                       :which-key "Sort")

    ;; Priority (m p)
    "m p"   '(:ignore t                      :which-key "priority")
    "m p d" '(org-priority-down              :which-key "Priority down")
    "m p p" '(org-priority                   :which-key "Priority")
    "m p u" '(org-priority-up                :which-key "Priority up")

    ;; Org-roam (m m)
    "m m"     '(:ignore t                    :which-key "org-roam")
    "m m D"   '(org-roam-demote-entire-buffer :which-key "Demote buffer")
    "m m f"   '(org-roam-node-find           :which-key "Find node")
    "m m F"   '(org-roam-ref-find            :which-key "Find ref")
    "m m g"   '(org-roam-graph               :which-key "Graph")
    "m m i"   '(org-roam-node-insert         :which-key "Insert node")
    "m m I"   '(org-id-get-create            :which-key "Create ID")
    "m m m"   '(org-roam-buffer-toggle       :which-key "Toggle buffer")
    "m m M"   '(org-roam-buffer-display-dedicated :which-key "Dedicated buffer")
    "m m n"   '(org-roam-capture             :which-key "Capture")
    "m m r"   '(org-roam-refile              :which-key "Refile")
    "m m R"   '(org-roam-link-replace-all    :which-key "Replace all links")
    ;; Dailies (m m d)
    "m m d"   '(:ignore t                    :which-key "dailies")
    "m m d b" '(org-roam-dailies-goto-previous-note :which-key "Previous note")
    "m m d d" '(org-roam-dailies-goto-date   :which-key "Goto date")
    "m m d D" '(org-roam-dailies-capture-date :which-key "Capture date")
    "m m d f" '(org-roam-dailies-goto-next-note :which-key "Next note")
    "m m d m" '(org-roam-dailies-goto-tomorrow :which-key "Goto tomorrow")
    "m m d M" '(org-roam-dailies-capture-tomorrow :which-key "Capture tomorrow")
    "m m d n" '(org-roam-dailies-capture-today :which-key "Capture today")
    "m m d t" '(org-roam-dailies-goto-today  :which-key "Goto today")
    "m m d y" '(org-roam-dailies-goto-yesterday :which-key "Goto yesterday")
    "m m d Y" '(org-roam-dailies-capture-yesterday :which-key "Capture yesterday")
    "m m d -" '(org-roam-dailies-find-directory :which-key "Find directory")
    ;; Node properties (m m o)
    "m m o"   '(:ignore t                    :which-key "node properties")
    "m m o a" '(org-roam-alias-add           :which-key "Add alias")
    "m m o A" '(org-roam-alias-remove        :which-key "Remove alias")
    "m m o t" '(org-roam-tag-add             :which-key "Add tag")
    "m m o T" '(org-roam-tag-remove          :which-key "Remove tag")
    "m m o r" '(org-roam-ref-add             :which-key "Add ref")
    "m m o R" '(org-roam-ref-remove          :which-key "Remove ref")))

;; Insert links with titles from clipboard URLs
(use-package org-cliplink
  :commands org-cliplink)

;; Drag-and-drop images, screenshots
(use-package org-download
  :after org
  :commands (org-download-screenshot org-download-clipboard org-download-yank)
  :config
  (setq org-download-method 'directory
        org-download-image-dir "images"
        org-download-heading-lvl nil))

;; Plot tables as graphs
(use-package gnuplot
  :commands (gnuplot-mode gnuplot-make-buffer org-plot/gnuplot))

(use-package org-modern
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-star '("◉" "○" "●" "○" "●" "○" "●"))
  (org-modern-hide-stars nil)
  (org-modern-table-vertical 1)
  (org-modern-table-horizontal 0.2)
  :config
  (set-face-attribute 'org-modern-symbol nil :family "Iosevka Nerd Font"))

(defun my/org-mode-visual-fill ()
  (setq visual-fill-column-width 120
        visual-fill-column-center-text t)
  (visual-fill-column-mode 1))

(use-package visual-fill-column
  :hook (org-mode . my/org-mode-visual-fill))

(with-eval-after-load 'org
  (org-babel-do-load-languages
      'org-babel-load-languages
      '((emacs-lisp . t)
      (python . t)))

  (push '("conf-unix" . conf-unix) org-src-lang-modes)

  ;; This is needed as of Org 9.2
  (require 'org-tempo)

  (add-to-list 'org-structure-template-alist '("sh" . "src shell"))
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
  (add-to-list 'org-structure-template-alist '("py" . "src python")))

;; Automatically tangle our Emacs.org config file when we save it
(defun my/org-babel-tangle-config ()
  "Tangle the Emacs config file if it's the one being saved."
  (when (string-equal (buffer-file-name)
                      (expand-file-name "~/.config/emacs/emacs.org"))
    ;; Dynamic scoping to the rescue
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-tangle))))

(add-hook 'after-save-hook #'my/org-babel-tangle-config)

(use-package org-roam
  :ensure t
  :init
  (setq org-roam-v2-ack t)
  (setq org-roam-node-display-template
        (concat "${title:*} "
            (propertize "${tags:50}" 'face 'org-tag)))
  :custom
  (org-roam-directory my/org-roam-dir)
  (org-roam-completion-everywhere t)
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         :map org-mode-map
         ("C-M-i"    . completion-at-point)
         ("C-c n r"  . org-roam-refile))
  :config
  (org-roam-setup))

(require 'project)

(defvar my/project-buffer-skip-regexp
  (rx bos "*" (or "Messages" "Warnings" "scratch" "Backtrace"
                  "Compile-Log" "Async-native-compile-log"
                  "Native-compile-Log" "Flymake log"))
  "Buffer names matching this are skipped when cycling project buffers.
Most noise buffers never show up anyway — they only qualify as project
buffers if their `default-directory' happens to sit under the project
root — but the ones that do are never worth cycling through.")

(defvar my/project-buffer-skip-project 'none
  "Buffers of the current project while a project cycle command runs.
Set to `none' when point is not inside a project.")

(defun my/project-buffer-skip-p (_window buf _bury-or-kill)
  "Return non-nil if BUF should be skipped when cycling project buffers."
  (or (and (listp my/project-buffer-skip-project)
           (not (memq buf my/project-buffer-skip-project)))
      (string-match-p my/project-buffer-skip-regexp (buffer-name buf))))

(defun my/cycle-project-buffer (fn)
  "Call FN (`previous-buffer' or `next-buffer') limited to project buffers."
  (let* ((pr (project-current nil))
         ;; Computed once per keypress, not once per candidate buffer.
         (my/project-buffer-skip-project (if pr (project-buffers pr) 'none))
         (switch-to-prev-buffer-skip #'my/project-buffer-skip-p))
    (funcall fn)))

(defun my/previous-project-buffer ()
  "Go back to the previous project buffer shown in this window."
  (interactive)
  (my/cycle-project-buffer #'previous-buffer))

(defun my/next-project-buffer ()
  "Go forward to the next project buffer in this window's history."
  (interactive)
  (my/cycle-project-buffer #'next-buffer))

(general-define-key
 ;; cmd+shift+[ / ] — back/forward within the current project.
 "s-{"     'my/previous-project-buffer
 "s-}"     'my/next-project-buffer
 ;; cmd+shift+ctrl+[ / ] — back/forward across all buffers.
 "C-s-{"   'previous-buffer
 "C-s-}"   'next-buffer)

(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  (setq tramp-use-connection-share nil)       ; let SSH config handle multiplexing
  (setq remote-file-name-inhibit-locks t)     ; no .#lockfiles on remote
  (setq tramp-verbose 1)                      ; minimal logging
  (setq vc-handled-backends '(Git))           ; only check git, skip others on remote
  (setq tramp-use-scp-direct-remote-copying t)) ; faster file transfers

(use-package treesit
    :ensure nil
    :mode (("\\.tsx\\'" . tsx-ts-mode)
           ("\\.ts\\'"  . typescript-ts-mode)
           ("\\.mts\\'" . typescript-ts-mode)
           ("\\.js\\'"  . js-ts-mode)           ; plain JS files
           ("\\.mjs\\'" . js-ts-mode)
           ("\\.cjs\\'" . js-ts-mode)
           ("\\.jsx\\'" . tsx-ts-mode)
           ("\\.rs\\'" . rust-ts-mode)
           ("\\.json\\'" .  json-ts-mode)
           ("Dockerfile\\'" . dockerfile-ts-mode)
           ("\\.prisma\\'" . prisma-ts-mode)
           ("\\.py\\'" . python-ts-mode)
           ("\\.go\\'" . go-ts-mode)
           ("\\.ya?ml\\'" . yaml-ts-mode)
           )
    :preface
    (defun os/setup-install-grammars ()
      "Install Tree-sitter grammars if they are absent."
      (interactive)
      (dolist (grammar
               '((css . ("https://github.com/tree-sitter/tree-sitter-css" "v0.20.0"))
                 (bash "https://github.com/tree-sitter/tree-sitter-bash")
                 (html . ("https://github.com/tree-sitter/tree-sitter-html" "v0.20.1"))
                 (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript" "v0.21.2" "src"))
                 (json . ("https://github.com/tree-sitter/tree-sitter-json" "v0.20.2"))
                 (python . ("https://github.com/tree-sitter/tree-sitter-python" "v0.25.0"))
                 (go "https://github.com/tree-sitter/tree-sitter-go" "v0.20.0")
                 (rust "https://github.com/tree-sitter/tree-sitter-rust" "v0.24.0")
                 (markdown "https://github.com/ikatyang/tree-sitter-markdown")
                 (make "https://github.com/alemuller/tree-sitter-make")
                 (elisp "https://github.com/Wilfred/tree-sitter-elisp")
                 (cmake "https://github.com/uyha/tree-sitter-cmake")
                 (c "https://github.com/tree-sitter/tree-sitter-c")
                 (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
                 (toml "https://github.com/tree-sitter/tree-sitter-toml")
                 (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src"))
                 (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src"))
                 (yaml . ("https://github.com/ikatyang/tree-sitter-yaml" "v0.5.0"))
                 (pkl . ("https://github.com/apple/tree-sitter-pkl" "v0.20.0"))
                 (prisma "https://github.com/victorhqc/tree-sitter-prisma")))
        (add-to-list 'treesit-language-source-alist grammar)
        ;; Only install `grammar' if we don't already have it
        ;; installed. However, if you want to *update* a grammar then
        ;; this obviously prevents that from happening.
        (unless (treesit-language-available-p (car grammar))
          (treesit-install-language-grammar (car grammar)))))

    ;; Optional, but recommended. Tree-sitter enabled major modes are
    ;; distinct from their ordinary counterparts.
    ;;
    ;; You can remap major modes with `major-mode-remap-alist'. Note
    ;; that this does *not* extend to hooks! Make sure you migrate them
    ;; also
    (dolist (mapping
             '((python-mode . python-ts-mode)
               (css-mode . css-ts-mode)
               (rust-mode . rust-ts-mode)
               (typescript-mode . typescript-ts-mode)
               (js-mode . js-ts-mode)
               (js2-mode . js-ts-mode)
               (c-mode . c-ts-mode)
               (c++-mode . c++-ts-mode)
               (c-or-c++-mode . c-or-c++-ts-mode)
               (bash-mode . bash-ts-mode)
               (css-mode . css-ts-mode)
               (json-mode . json-ts-mode)
               (js-json-mode . json-ts-mode)
               (yaml-mode . yaml-ts-mode)
               (go-mode . go-ts-mode)
               (dockerfile-mode . dockerfile-ts-mode)
               (sh-mode . bash-ts-mode)
               (sh-base-mode . bash-ts-mode)))
      (add-to-list 'major-mode-remap-alist mapping))
    :config
    (os/setup-install-grammars))

(use-package yasnippet
  :diminish yas-minor-mode
  :hook ((prog-mode . yas-minor-mode)
         (org-mode  . yas-minor-mode))
  :config (yas-reload-all))

(use-package yasnippet-snippets
  :after yasnippet)

(use-package lsp-mode
  :init
  ;; set prefix for lsp-command-keymap (few alternatives - "C-l", "C-c l")
  (setq lsp-keymap-prefix "C-c l")
  ;; Disable noisy TRAMP LSP clients that interfere with gopls
  (setq lsp-disabled-clients '(semgrep-ls-tramp golangci-lint-tramp))
  :custom
  (lsp-enable-snippet t)
  (lsp-headerline-breadcrumb-enable t)
  (lsp-modeline-diagnostics-enable t)
  (lsp-modeline-code-actions-enable t)
  (lsp-completion-provider :capf)
  (lsp-idle-delay 0.2)
  (lsp-eldoc-enable-hover nil)
  (lsp-signature-auto-activate nil)
  ;; Inlay hints: show inferred types beside the code (e.g. rust-analyzer's
  ;; `let x: i32'). This master toggle both registers the inlayHint client
  ;; capability and is what gates rust-analyzer's `typeHints'. With it non-nil
  ;; lsp-mode auto-enables `lsp-inlay-hints-mode' for any server that supports
  ;; textDocument/inlayHint. Per-language type hints (TS, Go) are enabled in
  ;; their own sections below.
  (lsp-inlay-hint-enable t)
  ;; Performance tuning
  (lsp-log-io nil)                          ; disable IO logging for better performance
  (lsp-enable-file-watchers nil)            ; disable file watchers (can be slow on large projects)
  (lsp-file-watch-threshold 1500)           ; or increase threshold if you enable watchers
  (lsp-enable-folding nil)                  ; disable if you don't use code folding
  (lsp-enable-on-type-formatting nil)       ; disable on-type formatting (can be slow)
  (lsp-semantic-tokens-enable nil)          ; disable if tree-sitter handles highlighting
  (lsp-lens-enable nil)                     ; disable code lens (can be slow)
  (lsp-keep-workspace-alive nil)            ; don't keep dead workspaces in memory
  :hook (;; replace XXX-mode with concrete major-mode(e. g. python-mode)
         ;;(XXX-mode . lsp-deferred)
         ((tsx-ts-mode
           typescript-ts-mode
           python-ts-mode
           js-ts-mode
           go-ts-mode
           rust-ts-mode
           rustic-mode          ; actual major mode for .rs (derives from rust-ts-mode)
           c-ts-mode
           c++-ts-mode
           bash-ts-mode
           css-ts-mode
           html-ts-mode
           json-ts-mode
           yaml-ts-mode
           dockerfile-ts-mode) . lsp-deferred)
         ;; if you want which-key integration
         (lsp-mode . lsp-enable-which-key-integration))
  :config
  ;; `lsp-inlay-hints-mode' is auto-enabled by lsp-mode for every server that
  ;; advertises textDocument/inlayHint, because `lsp-inlay-hint-enable' (above)
  ;; is non-nil -- no manual hook needed.
  ;; Ignore common large directories if file watchers are enabled.
  ;; If files change in these dirs (e.g. npm install), run M-x lsp-workspace-restart
  (dolist (dir '("[/\\\\]\\.venv\\'"
                 "[/\\\\]node_modules\\'"
                 "[/\\\\]__pycache__\\'"
                 "[/\\\\]\\.cache\\'"
                 "[/\\\\]dist\\'"
                 "[/\\\\]build\\'"))
    (add-to-list 'lsp-file-watch-ignored-directories dir))
  :commands lsp lsp-deferred)

(with-eval-after-load 'lsp-mode
  (defun my/lsp-describe-thing-at-point-focus ()
    "Describe symbol at point and focus the LSP help window."
    (interactive)
    (lsp-describe-thing-at-point)
    (let ((win (get-buffer-window "*lsp-help*" 0)))
      (when (window-live-p win)
        (select-window win))))
  (general-define-key
   :states 'normal
   :keymaps 'lsp-mode-map
   "g d" #'lsp-find-definition
   "g r" #'lsp-find-references
   "g i" #'lsp-find-implementation
   "g K" #'my/lsp-describe-thing-at-point-focus))

(use-package lsp-ui
  :hook (lsp-mode . lsp-ui-mode)
  :custom
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-delay 0)                           ; show doc instantly (no delay)
  (lsp-ui-doc-position 'at-point)
  (lsp-ui-doc-show-with-cursor nil)              ; don't show on cursor movement
  (lsp-ui-doc-show-with-mouse t)                 ; show on mouse hover
  (lsp-ui-doc-max-width 180)                     ; wider doc popup
  (lsp-ui-doc-max-height 40)                     ; taller doc popup
  (lsp-ui-sideline-show-hover nil)
  (lsp-ui-sideline-show-code-actions t)
  (lsp-ui-sideline-ignore-duplicate t)
  (lsp-ui-sideline-diagnostic-max-lines 5)
  ;; Peek - inline preview for definitions/references
  (lsp-ui-peek-enable t)                         ; enable peek feature
  (lsp-ui-peek-show-directory t)                 ; show file path in peek
  :commands lsp-ui-mode
  :config
  (defun my/lsp-doc-focus ()
    "Show lsp-ui-doc at point and focus it for scrolling. Press `q' to dismiss."
    (interactive)
    (lsp-ui-doc-show)
    (run-with-idle-timer 0.5 nil #'lsp-ui-doc-focus-frame))
  (define-key lsp-ui-doc-frame-mode-map [escape] #'lsp-ui-doc-unfocus-frame)
  (general-define-key
   :states 'normal
   :keymaps 'lsp-mode-map
   "K" #'my/lsp-doc-focus))

(use-package lsp-treemacs
  :commands lsp-treemacs-errors-list)

(use-package flycheck
  :ensure t
  :init (global-flycheck-mode)
  :bind (:map flycheck-mode-map
              ("M-n" . flycheck-next-error) ; optional but recommended error navigation
              ("M-p" . flycheck-previous-error)))

(setq lsp-javascript-display-variable-type-hints t)
;; (setq lsp-javascript-display-parameter-name-hints "all")   ; "none" | "literals" | "all"
;; (setq lsp-javascript-display-return-type-hints t)
;; (setq lsp-javascript-display-property-declaration-type-hints t)

(use-package lsp-pyright
  :ensure t
  :init
  ;; Load lsp-pyright before lsp-mode starts for python
  (with-eval-after-load 'lsp-mode
    (require 'lsp-pyright))
  :custom
  (lsp-pyright-langserver-command "pyright") ; or basedpyright
  (lsp-pyright-python-executable-cmd "python3")
  ;; Optional trims:
  ;; (lsp-pyright-use-library-code-for-types t)
  (lsp-pyright-type-checking-mode "off")
  )

(use-package pyvenv
  :hook (python-ts-mode . pyvenv-mode))

(use-package uv-mode
  :hook (python-ts-mode . uv-mode-auto-activate-hook))

(setq lsp-go-analyses '((shadow . t)
                        (simplifycompositelit . :json-false)))

;; Don't insert parameter placeholders in function completions.
;; Flip to t if you'd rather have snippet-style placeholders (you have
;; lsp-enable-snippet + yasnippet enabled).
(setq lsp-gopls-use-placeholders nil)

;; Disable gopls remote daemon mode (causes issues over TRAMP)
(setq lsp-go-gopls-server-args nil)

(with-eval-after-load 'lsp-mode
  (lsp-register-custom-settings
   '(("gopls.completeUnimported" t t)
     ("gopls.staticcheck" t t)
     ;; Inlay hints: show inferred variable types (rendering is enabled by
     ;; `lsp-inlay-hint-enable' in the lsp-mode block). `assignVariableTypes'
     ;; covers `x := f()'; `rangeVariableTypes' covers `for i, v := range ...'.
     ("gopls.hints.assignVariableTypes" t t)
     ("gopls.hints.rangeVariableTypes" t t))))

(defun lsp-go-install-save-hooks ()
  "Format buffer and organize imports via gopls before saving."
  (add-hook 'before-save-hook #'lsp-format-buffer t t)
  (add-hook 'before-save-hook #'lsp-organize-imports t t))
(add-hook 'go-ts-mode-hook #'lsp-go-install-save-hooks)

(use-package rust-mode
  :ensure t
  :init
  ;; Must be set before rust-mode loads: it decides rust-mode's parent
  ;; (rust-ts-mode vs prog-mode) at definition time.
  (setq rust-mode-treesitter-derive t))

(use-package rustic
  :ensure t
  :after (rust-mode)
  :custom
  ;; Let apheleia own formatting (see "Format on Save"); keep rustic from
  ;; also running rustfmt. `rustic-format-trigger' supersedes the obsolete
  ;; `rustic-format-on-save'; nil means "don't format automatically".
  (rustic-format-trigger nil)
  (rustic-cargo-use-last-stored-arguments t))

;; Pin rust-analyzer to its absolute path for portability across systems
;; (feeds `lsp-rust-analyzer-server-command').
(when-let ((ra (executable-find "rust-analyzer")))
  (setq rustic-analyzer-command (list ra)))

;; Inlay hints: variable type annotations (rust-analyzer `typeHints', e.g.
;; `let x: i32') are already on via `lsp-inlay-hint-enable' in the lsp-mode
;; block. Uncomment to also show parameter names at call sites and inferred
;; types along method chains:
;; (setq lsp-rust-analyzer-display-parameter-hints t)
;; (setq lsp-rust-analyzer-display-chaining-hints t)

(use-package markdown-mode
  :ensure t
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode))
  :custom
  (markdown-command "pandoc")
  (markdown-fontify-code-blocks-natively t))

(use-package grip-mode
  :ensure t
  :after markdown-mode
  :bind (:map markdown-mode-command-map
              ("g" . grip-mode)))

(editorconfig-mode 1)

(use-package corfu
  :custom
  (corfu-auto t)                                 ; enable auto completion
  (corfu-auto-delay 0.0)                         ; show completion popup instantly
  (corfu-auto-prefix 1)                          ; minimum prefix length for auto completion
  (corfu-cycle t)                                ; enable cycling through candidates
  (corfu-preselect 'valid)                       ; auto-select best match so its doc shows as you type
  (corfu-scroll-margin 5)                        ; margin when scrolling
  :bind (:map corfu-map
         ("TAB" . corfu-complete)                ; insert selected candidate (cycle with C-j/C-k)
         ([tab] . corfu-complete)
         ("S-TAB" . corfu-previous)
         ([backtab] . corfu-previous)
         ("C-g" . corfu-quit)
         ("RET" . corfu-complete))
  :init
  (global-corfu-mode)
  :config
  ;; evil-collection binds RET to `newline' in insert state for REPL buffers
  ;; (comint, agent-shell), and evil maps win over `corfu-map'. Bind RET in
  ;; corfu-map's insert-state map so it inserts the candidate while the popup is open.
  (with-eval-after-load 'evil-collection
    (evil-collection-define-key 'insert 'corfu-map
      (kbd "RET") #'corfu-insert
      (kbd "<return>") #'corfu-insert)))

;; Show documentation for selected candidate
(use-package corfu-popupinfo
  :ensure nil                                    ; built into corfu
  :after corfu
  :custom
  (corfu-popupinfo-delay '(0.0 . 0.0))           ; show doc instantly (initial . after-change)
  (corfu-popupinfo-hide nil)                      ; keep doc visible while navigating candidates
  (corfu-popupinfo-max-width 100)                ; wider doc popup
  (corfu-popupinfo-max-height 25)                ; taller doc popup
  :bind (:map corfu-map
         ("M-d" . corfu-popupinfo-toggle)        ; toggle doc popup
         ("M-p" . corfu-popupinfo-scroll-down)   ; scroll doc up (content moves down)
         ("M-n" . corfu-popupinfo-scroll-up))    ; scroll doc down (content moves up)
  :init
  (corfu-popupinfo-mode))

;; Add icons to completion candidates
(use-package kind-icon
  :after corfu
  :custom
  (kind-icon-default-face 'corfu-default)        ; use corfu face for icons
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

(use-package apheleia
  :init
  (apheleia-global-mode +1)
  :config
  ;; Map major modes to formatters
  (setf (alist-get 'prettier apheleia-formatters)
        '("prettier" "--stdin-filepath" filepath))
  (setf (alist-get 'black apheleia-formatters)
        '("black" "-q" "-"))
  (setf (alist-get 'rustfmt apheleia-formatters)
        '("rustfmt" "--emit" "stdout"))

  ;; Go is formatted by gopls (lsp-format-buffer + lsp-organize-imports on
  ;; save); disable apheleia's default gofmt mapping so they don't conflict.
  (setf (alist-get 'go-mode apheleia-mode-alist) nil)
  (setf (alist-get 'go-ts-mode apheleia-mode-alist) nil)
  (setf (alist-get 'typescript-ts-mode apheleia-mode-alist) 'prettier)
  (setf (alist-get 'tsx-ts-mode apheleia-mode-alist) 'prettier)
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) 'black)
  (setf (alist-get 'rust-ts-mode apheleia-mode-alist) 'rustfmt)
  ;; .rs buffers are `rustic-mode' (derives from rust-ts-mode); map it
  ;; explicitly so format-on-save doesn't rely on `rust-mode-treesitter-derive'.
  (setf (alist-get 'rustic-mode apheleia-mode-alist) 'rustfmt))

(use-package project
  :ensure nil
  :config
  ;; Recognize a directory as a project even without version control:
  ;; any folder containing one of these marker files is treated as a root.
  ;; e.g. `touch .project` in a non-git folder makes it a project.
  (setq project-vc-extra-root-markers '(".project" ".projectile"))
  ;; No project discovery at startup: `project-remember-projects-under' walks
  ;; the directory tree synchronously and freezes startup on large/deep trees.
  ;; The project list is persisted in `project-list-file', so already-known
  ;; projects survive restarts without re-scanning. To (re)scan for nested
  ;; repos on demand, run `my/discover-projects' (leader "pD").
  (setq project-switch-commands #'project-find-file)
  (global-set-key (kbd "C-c p") project-prefix-map))

(use-package transient
  :config
  ;; Make ESC work like C-g in transient popups
  (define-key transient-map [escape] #'transient-quit-one)

  ;; Better popup positioning - show below current window
  (setq transient-display-buffer-action
        '(display-buffer-below-selected
          (dedicated . t)
          (inhibit-same-window . t))))

(use-package magit
  :commands (magit-status magit-get-current-branch)
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  :config
  ;; Vim-like scroll commands
  (evil-define-key* '(normal visual) magit-mode-map
    "zt" #'evil-scroll-line-to-top
    "zz" #'evil-scroll-line-to-center
    "zb" #'evil-scroll-line-to-bottom)
(define-key magit-mode-map (kbd "SPC") nil)) ;; clear SPC from overriding map so leader key works

;; NOTE: Make sure to configure a GitHub token before using this package!
;; - https://magit.vc/manual/forge/Token-Creation.html#Token-Creation
;; - https://magit.vc/manual/ghub/Getting-Started.html#Getting-Started
(use-package forge
  :after magit)

(use-package diff-hl
  :hook ((prog-mode . diff-hl-mode)
         (org-mode  . diff-hl-mode)
         (dired-mode . (lambda ()
                         (unless (file-remote-p default-directory)
                           (diff-hl-dired-mode))))
         (magit-pre-refresh  . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config (diff-hl-flydiff-mode 1))

(use-package evil-nerd-commenter
  :bind ("M-/" . evilnc-comment-or-uncomment-lines))

;; Delimiters mode
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package kubernetes
  :ensure t
  :commands (kubernetes-overview)
  :custom
  (kubernetes-poll-frequency 3600)     ; don't poll kubectl in the background
  (kubernetes-redraw-frequency 3600))  ; refresh manually with `g'

;; Evil-friendly keybindings for the kubernetes buffers, so the overview's
;; default keys don't clash with evil normal-state motions.
(use-package kubernetes-evil
  :ensure t
  :after (kubernetes evil))

;; TRAMP access to pods uses Emacs' built-in `tramp-container' (the
;; `kubernetes' method), which obsoletes the old `kubernetes-tramp' package.
;; The method is auto-registered when tramp first loads, so no config is
;; needed here -- just open files / shells inside a pod, e.g.
;;   C-x C-f /kubernetes:<pod>:/path/to/file
;;   C-x C-f /kubernetes:<container>.<pod>:/path
;; Target namespace/context come from `tramp-kubernetes-namespace' (default
;; "default") and `tramp-kubernetes-context' (default: current kubectl context).

(defun my/k9s ()
  "Run k9s in a Ghostel terminal, prompting for a kubectl context.
Leave the prompt empty to run plain `k9s' on the current context."
  (interactive)
  (let* ((contexts (ignore-errors
                     (process-lines "kubectl" "config" "get-contexts" "-o" "name")))
         (context (completing-read "k8s context (empty for current): " contexts))
         (args (unless (string-empty-p context) (list "--context" context)))
         (buf (generate-new-buffer
               (if args (format "*k9s: %s*" context) "*k9s*"))))
    (require 'ghostel)
    (switch-to-buffer buf)
    (ghostel-exec buf "k9s" args)
    ;; `ghostel-exec' turns on `ghostel-mode', which resets buffer-local
    ;; variables, so these have to be set after it.
    (with-current-buffer buf
      ;; Hide the cursor: stop k9s from changing it, and make evil's
      ;; emacs-state cursor "no cursor" (evil treats a plain nil as "leave it").
      (setq-local ghostel-ignore-cursor-change t
                  evil-emacs-state-cursor '(nil)
                  cursor-in-non-selected-windows nil
                  cursor-type nil)
      (when (bound-and-true-p evil-local-mode)
        (evil-emacs-state)))))

(use-package vterm
  :commands vterm
  :config
  (setq vterm-shell "zsh")                       ;; Set this to customize the shell to launch
  (setq vterm-max-scrollback 10000)

  (defun my/vterm-new ()
    "Create a new vterm buffer in the current window."
    (interactive)
    (let ((display-buffer-alist nil))  ; Temporarily disable display rules
      (vterm t))))

  ;;(setq term-prompt-regexp "^[^#$%>\n]*[#$%>] *")  ;; Set this to match your custom shell prompt
  ;;(with-eval-after-load 'vterm
  ;;  (evil-set-initial-state 'vterm-mode 'emacs)))

(use-package multi-vterm
  :after vterm
  :config
  (setq multi-vterm-dedicated-window-height-percent 30)

  ;; Start vterm in insert state
  (evil-define-key 'insert vterm-mode-map (kbd "<escape>") #'evil-normal-state)

  (add-hook 'vterm-mode-hook
            (lambda ()
              (setq-local evil-insert-state-cursor 'bar)
              (evil-insert-state))))

(use-package eat
  :ensure t)

(use-package ghostel
  :ensure t
  :commands (ghostel ghostel-project ghostel-next ghostel-previous
             ghostel-list-buffers ghostel-project-list-buffers
             ghostel-project-next ghostel-project-previous)
  :config
  ;; Offer Ghostel from the project switcher (C-x p p)
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t))

;; `ghostel' is autoloaded, so calling it here loads the package on demand.
(defun my/ghostel-new ()
  "Create a new Ghostel terminal buffer."
  (interactive)
  (ghostel '(4)))

(defun my/ghostel-project-new ()
  "Create a new Ghostel terminal buffer in the current project's root."
  (interactive)
  (ghostel-project '(4)))

;; Evil integration: start terminals in insert state, ESC to normal, etc.
(use-package evil-ghostel
  :ensure t
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode))

(use-package agent-shell
  :ensure t
  ;; Commands bound under the SPC a leader that lack their own autoload
  ;; cookie need a stub here, or the binding hits a void function.
  :commands (agent-shell
             agent-shell-anthropic-start-claude-code
             agent-shell-switch-buffer
             agent-shell-interrupt
             agent-shell-send-region
             agent-shell-send-file
             agent-shell-send-other-file
             agent-shell-send-screenshot
             agent-shell-send-clipboard-image
             agent-shell-insert-shell-command-output
             agent-shell-set-session-model
             agent-shell-set-session-mode
             agent-shell-cycle-session-mode
             agent-shell-set-session-thought-level)
  :config
  ;; Reuse your existing Claude Code subscription/login.
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  ;; Show the session cost in the header.
  (setopt agent-shell-show-cost-indicator t)
  ;; Don't keep a writable prompt at the buffer end during the agent's turn.
  (setopt agent-shell-persistent-prompt-enabled nil)
  ;; No line numbers in the agent-shell buffer.
  (add-hook 'agent-shell-mode-hook
            (lambda () (display-line-numbers-mode 0))))

;; --- API-key billing instead of subscription? Swap the setq above for: ---
;; (setq agent-shell-anthropic-authentication
;;       (agent-shell-anthropic-make-authentication
;;        :api-key (lambda () (getenv "ANTHROPIC_API_KEY"))))

(use-package rg)

(use-package dired
    :ensure nil
    :init
    (setq dired-kill-when-opening-new-dired-buffer t)
    ;; macOS ships BSD ls, which rejects GNU switches like
    ;; --group-directories-first and --dired. Use GNU coreutils' gls
    ;; (brew install coreutils) so dired-listing-switches work.
    (when-let ((gls (executable-find "gls")))
      (setq insert-directory-program gls
            dired-use-ls-dired t))
    :commands (dired dired-jump)
    :bind (("C-x C-j" . dired-jump))
    :custom ((dired-listing-switches "-agho --group-directories-first"))
    :config
    (evil-collection-define-key 'normal 'dired-mode-map
      "h" 'dired-up-directory
      "l" 'dired-find-file)
    (with-eval-after-load 'dired
      (evil-define-key 'normal dired-mode-map (kbd "SPC") nil))) ;; clear SPC keybinding in dired so my/leader-keys works

(use-package nerd-icons-dired
  :hook (dired-mode . (lambda ()
                        (unless (file-remote-p default-directory)
                          (nerd-icons-dired-mode))))
  :config
  (set-face-attribute 'dired-directory nil :foreground "#89B4FA" :weight 'bold))

(use-package diredfl
  :ensure t
  :hook (dired-mode . diredfl-mode))

  ;;(use-package dired-open
  ;;  :after dired
  ;;  :config
  ;;  ;; Doesn't work as expected!
  ;;  ;;(add-to-list 'dired-open-functions #'dired-open-xdg t)
  ;;  (setq dired-open-extensions '(("png" . "feh")
  ;;                                ("mkv" . "mpv"))))

  (use-package dired-hide-dotfiles
    :hook (dired-mode . (lambda ()
                          (unless (file-remote-p default-directory)
                            (dired-hide-dotfiles-mode))))
    :config
    (evil-collection-define-key 'normal 'dired-mode-map
      "H" 'dired-hide-dotfiles-mode))

(let ((local-config (expand-file-name "local.el" "~/.config/emacs/")))
  (when (file-exists-p local-config)
    (load local-config nil 'nomessage)))
