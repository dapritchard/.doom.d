;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
(setq user-full-name "David Pritchard"
      user-mail-address "david.al.pritchard@gmail.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom. Here
;; are the three important ones:
;;
;; + `doom-font'
;; + `doom-variable-pitch-font'
;; + `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;;
;; They all accept either a font-spec, font string ("Input Mono-12"), or xlfd
;; font string. You generally only need these two:
;; (setq doom-font (font-spec :family "monospace" :size 12 :weight 'semi-light)
;;       doom-variable-pitch-font (font-spec :family "sans" :size 13))

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'doom-spacegrey)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/Dev/org/")

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)


;; Here are some additional functions/macros that could help you configure Doom:
;;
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


;; Begin personal customizations -----------------------------------------------

;; Doom freezing after `doom upgrade' on 2024-07-30.
;; https://github.com/doomemacs/doomemacs/issues/7628#issuecomment-1917808642
;; https://www.reddit.com/r/emacs/comments/197zbtu/how_to_prevent_emacs_freezing_on_macos_seeking/
;; https://discord.com/channels/406534637242810369/1273640403974750379/1273640403974750379
(setq diff-hl-update-async nil)

;; Peek at the diff for the hunk at point in an inline popup, without leaving
;; the buffer for magit-status. Inside the popup, n/p (or ]/[) step through the
;; file's hunks, r reverts and S stages (see `diff-hl-show-hunk-map'). "d" is
;; free under SPC g; "h" is taken by `+vc/browse-at-remote-homepage'.
(map! :leader :desc "Show hunk at point" "g d" #'diff-hl-show-hunk)

;; EPG/GPG configuration for macOS
;; Ensure Emacs can communicate with GPG agent properly
(setq epg-pinentry-mode 'loopback)  ;; Allow Emacs to handle passphrase prompts
(setenv "GPG_AGENT_INFO" nil)       ;; Let GPG find the agent automatically

;; swap the location of the meta and super keys. The mac-* variables are read by
;; the emacs-mac port, the ns-* ones by the stock NS/Cocoa build (emacs-plus);
;; setting both lets this config run unchanged on either.
(setq mac-command-modifier 'meta
      mac-option-modifier 'super
      mac-right-option-modifier 'super
      ns-command-modifier 'meta
      ns-option-modifier 'super
      ns-right-option-modifier 'super)

;; ;; In ~/.emacs.d/docs/faq.org it says that doom env already provides this
;; ;; functionality. See the "Doom can't find my executables/doesn't inherit the
;; ;; correct PATH" section.
;; (use-package exec-path-from-shell
;;   :config
;;   (when (display-graphic-p)
;;     (exec-path-from-shell-initialize)))

;; ;; from ~/.emacs.d/docs/faq.org
;; (add-to-list 'initial-frame-alist '(fullscreen . maximized))

;; ;; https://github.com/hlissner/doom-emacs/issues/3862
;; ;; https://www.reddit.com/r/emacs/comments/i4uh6w/emacs_hanging_on_osx/
;; (after! which-key
;;   (setq which-key-allow-imprecise-window-fit nil))

;; This advice inserts a comment when hitting RET or "o", etc., which is the
;; default vim behavior. However, on average I find that behavior to be more
;; annoying than helpful so I turn it off
(advice-remove 'newline-and-indent
               #'+default--newline-indent-and-continue-comments-a)
(advice-remove 'evil-open-below
               #'+evil--insert-newline-below-and-respect-comments-a)


;; load config files -----------------------------------------------------------

(load! "lisp/utils/notify-macos.el")
(load! "lisp/org-clock-csv-utils/org-clock-csv-utils.el")


;; general keybindings --------------------------------------------------------

(general-def
  ;; ;; Commented out to prevent me stretching too frequently (arm fatigue)
  ;; "C-9" #'previous-buffer
  ;; "C-0" #'next-buffer
  "M-[" #'scroll-down-line
  "M-]" #'scroll-up-line
  "C-\\" #'text-scale-increase
  "s-t" #'transpose-frame
  "M-c" 'kill-ring-save
  "M-v" 'yank)

;; TODO: add mac copy/paste keybindings: https://emacs.stackexchange.com/questions/62227/enable-os-x-keys-in-emacs

(general-def '(normal motion)
  ;; ;; Commented out to prevent me from reaching for keys on the edges of the
  ;; ;; keyboard too frequently (arm fatigue)
  ;; "8" #'basic-save-buffer
  ;; "9" #'evil-beginning-of-visual-line
  ;; "0" #'evil-last-non-blank
  "-" #'kill-current-buffer
  "RET" #'evil-last-non-blank
  "<delete>"  #'evil-beginning-of-visual-line
  )

;; ;; TAB is bound to `better-jumper-jump-forward', which is also bound to "C-i",
;; ;; so let's make it perform indentation since that is what I'm used to from
;; ;; regular Emacs
;; (general-def '(normal visual motion)
;;   "TAB" #'evil-indent)

;; by default "C-j" is bound to an alias for newline in insert mode, and is
;; bound `electric-newline-and-maybe-indent' in the global map, but I like to
;; use this keybinding in some minor modes and fall back to the global
;; definition otherwise
(general-def 'insert
  "C-j" nil)

;; TODO: keybinding for refreshing ivy-occur
;; https://www.reddit.com/r/emacs/comments/99n7er/question_refresh_occur_buffer/


;; truncate lines management --------------------------------------------------

;; the default behavior for when lines are longer than the window size is line
;; wrapping, but set programming modes to truncate lines instead. Note that we
;; could use `(set-default truncate-lines t)' to set this globally, but I prefer
;; line wrap for comint modes.
(defun use-truncate-lines () (setq-local truncate-lines t))
(add-hook 'prog-mode-hook 'use-truncate-lines)
(add-hook 'dired-mode 'use-truncate-lines)
(add-hook 'yaml-mode 'use-truncate-lines)
(add-hook 'ivy-occur-grep-mode 'use-truncate-lines)

(general-def 'doom-leader-toggle-map
  "t" #'toggle-truncate-lines)


;; visual-fill-column ---------------------------------------------------------

;; Soft-wrap at a fixed column width instead of window edge
(use-package! visual-fill-column
  :config
  (setq-default visual-fill-column-width 100
                visual-fill-column-center-text nil)

  (defun my/visual-line-mode-setup ()
    "Enable visual-fill-column when visual-line-mode is on, disable when off."
    (visual-fill-column-mode (if visual-line-mode 1 -1)))

  (add-hook 'visual-line-mode-hook #'my/visual-line-mode-setup))

;; adaptive-wrap ---------------------------------------------------------------

;; Preserve indentation on soft-wrapped lines (e.g. markdown lists)
(use-package! adaptive-wrap
  :hook (visual-line-mode . adaptive-wrap-prefix-mode))


;; window movement ------------------------------------------------------------

(general-def
  "s-h" #'evil-window-left
  "s-j" #'evil-window-down
  "s-k" #'evil-window-up
  "s-l" #'evil-window-right)


;; dired ----------------------------------------------------------------------

;; https://stackoverflow.com/a/6845470/5518304 for opening certain filetypes
;; with an external viewer

;; ;; `dired-find-file-other-window' is bound to "g-O", but I can never remember it
;; (general-def 'normal dired-mode-map
;;   "o" #'dired-find-file-other-window)

(after! dired
  ;; Disable dired-omit-mode by default (can still toggle with M-x dired-omit-mode)
  (setq dired-omit-mode nil)

  (general-unbind 'normal 'dired-mode-map
    "-"))

;; Info -----------------------------------------------------------------------

;; FIXME: the keybindings below get overwritten somehow, I have to exectute them
;; by re-exectute the command each time I restart Emacs.

;; `Info-scroll-down' is DEL in normal state, but `Info-state-up' doesn't have a
;; keybinding, so let's make it next to DEL, noting that "=" is unused.
;; Additionally, I swap the keybindings for the two, since I'm most often
;; reaching for `Info-scroll-down'.
(general-def 'normal 'Info-mode-map
  "=" #'Info-scroll-down
  "DEL" #'Info-scroll-up)


;; Ibuffer --------------------------------------------------------------------

;; FIXME: we shouldn't have to load these packages in the config
(require 'ibuffer)
(require 'ibuf-ext)

;; inform Ibuffer to use the saved filter groups
(add-hook 'ibuffer-mode-hook
          (lambda () (ibuffer-switch-to-saved-filter-groups "default")))

;; specify groupings for Ibuffer entries.  See https://www.emacswiki.org/emacs/IbufferMode for
;; more details.
(setq ibuffer-saved-filter-groups
      (quote (("default"
               ("R" (mode . ess-r-mode))
               ("Python" (mode . python-mode))
               ("C/C++" (or (mode . c-mode)
                            (mode . c++-mode)))
               ("LaTeX" (or (mode . latex-mode)
                            (mode . bibtex-mode)))
               ("shell" (mode . sh-mode))
               ("Lisp" (or (mode . lisp-mode)
                           (mode . scheme-mode)))
               ("emacs" (or (mode . lisp-interaction-mode)
                            (mode . emacs-lisp-mode)))
               ("dired" (mode . dired-mode))
               ("processes" (or (mode . inferior-ess-r-mode)
                                (mode . inferior-ess-mode)
                                (mode . inferior-python-mode)
                                (mode . term-mode)
                                (mode . shell-mode)
                                (mode . slime-repl-mode)
                                (mode . geiser-repl-mode)))
               ("Org" (mode . org-mode))
               ("documentation" (or (mode . Info-mode)
                                    (mode . helpful-mode)
                                    (mode . Man-mode)
                                    (mode . ess-r-help-mode)))))))

;; change the width of the first column.  See
;; https://emacs.stackexchange.com/a/623/15552
(setq ibuffer-formats
      '((mark modified read-only " "
              (name 40 40 :left :elide) ; change: the two 40 values were originally 18's
              " "
              (size 9 -1 :right)
              " "
              (mode 16 16 :left :elide)
              " " filename-and-process)
        (mark " "
              (name 16 -1)
              " " filename)))

;; ignore buffers created by polymode
(add-to-list 'ibuffer-never-show-predicates "\\*help\\[R\\]\\(.*\\)\\[head-tail\\]")
(add-to-list 'ibuffer-never-show-predicates "\\*help\\[R\\]\\(.*\\)\\*\\[R\\]")


;; abbrev ----------------------------------------------------------------------

(use-package! abbrev
  :defer 1
  :custom
  (abbrev-mode 1)
  :config
  (when (file-exists-p abbrev-file-name)
    (quietly-read-abbrev-file)))


;; compilation -----------------------------------------------------------------

(defvar notify-macos-sound-preference "pop"
  "Defines a default sound that can be used when providing a
  macOS notification. The default available sound choices can be
  found in /System/Library/Sounds for macOS 10.15.7")

(defun compilation-finish-notify-macos (buffer msg)
  "Provide a system notification based on a compilation buffer.
This function is useful when added to the hook
`compilation-finish-functions'."
  ;; Another potentially useful value is `compilation-directory', however macOS
  ;; notifications truncates our messages so there isn't enough space to include
  ;; that information.
  (let* ((cmd-args (buffer-local-value 'compilation-arguments buffer))
         (cmd-dir (buffer-local-value 'compilation-directory buffer))
         (cmd-args-cmd (car cmd-args))
         (msg-status (if (string= msg "finished\n") "success 🎉" "failure 💣"))
         (msg-title (concat "Compilation: " msg-status)))
    (notify-macos cmd-dir msg-title cmd-args-cmd notify-macos-sound-preference)))

(add-hook 'compilation-finish-functions 'compilation-finish-notify-macos)


;; persp / workspace -----------------------------------------------------------

(general-def 'doom-leader-workspace-map
  "1" #'+workspace/other)


;; .dir-locals.el --------------------------------------------------------------

;; `safe-local-variable-directories' is new in Emacs 30; on 29.x referencing it
;; is a void-variable error that aborts the rest of this file, so guard it.
(when (boundp 'safe-local-variable-directories)
  (add-to-list 'safe-local-variable-directories (expand-file-name "~/Dev"))
  ;; Worktrees live under ~/Worktrees, not ~/Dev, so trust their .dir-locals.el too.
  (add-to-list 'safe-local-variable-directories (expand-file-name "~/Worktrees")))


;; multiple-cursors
;; https://github.com/gabesoft/evil-mc/issues/83


;; artist mode -----------------------------------------------------------------

;; Not easy (possible?) to use a middle click with Apple Magic Mouse (or is it
;; macOS in general?), so remap the edit menu to the right click.
;; https://stackoverflow.com/a/24045691/5518304
;; (define-key artist-mode-map [down-mouse-3] 'artist-mouse-choose-operation)


;; org -------------------------------------------------------------------------

;; ;; (setq org-agenda-file-regexp "\\`[^.].*\\.org\\(_archive\\)?\\'")
;; (setq org-agenda-start-day "-7d")
;; ;; (setq org-agenda-start-day "-3d")
;; ;; (setq org-agenda-start-day "0d")
;; (setq org-agenda-span 15)
;; ;; (setq org-agenda-span 10)
;; ;; (setq org-agenda-span 5)

;; (add-to-list 'org-capture-templates
;;                '("t" "Personal todo" entry
;;                  (file+headline +org-capture-todo-file "Inbox")
;;                  "* %?\n%a Entered on %U" :prepend t))

(use-package! org

  :custom

  ;; Allows you to create a new node when refiling
  (org-refile-allow-creating-parent-nodes 'confirm)

  ;; Used by some of the Capture templates to construct the location of to-do
  ;; notes
  (+org-capture-todo-file "inbox.org")

  ;; Setting this to a non-nil value enables logging of state changes into a
  ;; per-entry drawer. A value of `t' corresponds to the LOGBOOK drawer.
  (org-log-into-drawer t)

  ;; Show only entries that have received clocked time on that day.
  (org-agenda-log-mode-items '(clock))

  ;; Specify which files are used for agenda display. These are relative to
  ;; `org-directory'
  (org-agenda-files '("gtd.org" "inbox.org"))

  ;; Specify what directory Org attach stores files to
  (org-attach-id-dir (expand-file-name "~/data/org-attach-data"))

  ;; Record a link to the attached file in `org-stored-links' (default is a link
  ;; to the original file location)
  (org-attach-store-link-p 'file)

  ;; Prevent Org from clocking out when the clocked entry is marked as DONE
  (org-clock-out-when-done nil)

  ;; The length at which the web page title that is extracted by `org-cliplink'
  ;; is truncated
  (org-cliplink-max-length 200)

  :config

  ;; Add keybindings. Why did I use `map!' here rather than a 'general' command
  ;; like I usually do?
  ;; FIXME: this doesn't work?
  (map! :after org-agenda
        :map org-agenda-mode-map
        :localleader
        "l" #'org-agenda-log-mode)

  ;; update the list of included Org modules
  (add-to-list 'org-modules 'org-checklist)

  ;; ;; Global to-do keywords. Based on Doom's default settings, but with added
  ;; ;; logging (i.e. ! and @). NOTE: for some reason this doesn't work if I place
  ;; ;; it in the `:custom' section.
  ;; (setq
  ;;  org-todo-keywords
  ;;  '((sequence "TODO(t!)" "PROJ(p)" "STRT(s!)" "WAIT(w@)" "HOLD(h@)" "|" "DONE(d!)" "KILL(k@)")
  ;;    (sequence "[ ](T)" "[-](S)" "[?](W)" "|" "[X](D)")))

  ;; ;; Attempting to move this to org-roam-capture-templates 2023-06-19
  ;; (add-to-list 'org-capture-templates
  ;;              `("k" "Knowledgebase" entry
  ;;                (file "knowledgebase.org")
  ;;                (file ,(expand-file-name (file-name-concat org-directory
  ;;                                         "capture-template-knowledgebase.txt")))
  ;;                :refile-targets ((("knowledgebase.org") :maxlevel . 3))))

  ;; Shadow the existing Capture "todo" entry. FIXME: both "t"s still show up in
  ;; the Capture templates.
  (add-to-list 'org-capture-templates
               '("t" "Personal todo" entry
                 (file+headline +org-capture-todo-file "Inbox")
                 "* %?\n%a Entered on %U" :prepend t))

  ;; For an overview of custom agenda commands see
  ;; https://orgmode.org/worg/org-tutorials/org-custom-agenda-commands.html and
  ;; https://orgmode.org/manual/Custom-Agenda-Views.html, but really the
  ;; `org-agenda-custom-commands' docstring provides better information than
  ;; either of the previously mentioned sources. Also see
  ;; https://github.com/rougier/emacs-gtd#agenda-setup-ii for the example this
  ;; definition was based upon
  (setq org-agenda-custom-commands
        `((;; key
           "g"
           ;; desc
           "Getting Things Done (GTD)"
           ;; (cmd1 cmd2 ...)
           ((todo "STRT"
                  (;; (org-agenda-skip-function
                   ;;  '(org-agenda-skip-entry-if 'deadline))
                   ;; (org-agenda-prefix-format "  %-12:c [%e] ")
                   (org-agenda-overriding-header "In progress\n")
                   (org-agenda-over)))
            (agenda nil
                    ((org-agenda-entry-types '(:deadline))
                     ;; (org-agenda-format-date "")
                     (org-deadline-warning-days 365)
                     (org-agenda-show-all-dates nil)
                     (org-agenda-time-grid nil)
                     (org-agenda-skip-deadline-if-done t)
                     ;; (org-agenda-include-deadlines nil)
                     (org-agenda-overriding-header "\nDeadlines\n")))
            (todo "TODO"
                  (;; (org-agenda-skip-function
                   ;;  '(org-agenda-skip-entry-if 'deadline))
                   ;; (org-agenda-prefix-format "  %?-12:c [%e] ")
                   (org-agenda-overriding-header "\nTasks\n")))
            (tags-todo "inbox"
                       ((org-agenda-prefix-format "  %?-12t% s")
                        (org-agenda-overriding-header "\nInbox\n")))
            (todo "IDEA"
                  (;; (org-agenda-skip-function
                   ;;  '(org-agenda-skip-entry-if 'deadline))
                   ;; (org-agenda-prefix-format "  %?-12:c [%e] ")
                   (org-agenda-overriding-header "\nSomeday\n"))))
           ;; match
           ((org-agenda-tag-filter-preset '("-@dev"))
            (org-agenda-prefix-format "  %?-12t% s")))))

  ;; Org Agenda settings
  (setq
   ;; the starting day relative to today
   org-agenda-start-day "-14d"
   ;; the total number of days that Org Agenda displays. Note that
   ;; `string-to-number' discards any characters after the number before
   ;; converting to an integer
   org-agenda-span (+ 8 (abs (string-to-number org-agenda-start-day))))

  ;; Keep the clock open between sessions (e.g. if you want to restart Emacs)
  ;; https://orgmode.org/manual/Clocking-Work-Time.html#Clocking-Work-Time
  (setq org-clock-persist t)
  (org-clock-persistence-insinuate)

  (load! "lisp/org-utilities/knowledgebase-open.el")
  (load! "lisp/org-utilities/knowledgebase-counsel-goto.el"))

;; HACK: I simply want to list all headlines in 20230619210159-knowledgebase.org
;; but I couldn't figure out how to do it without adding a tag to everything and
;; then filtering on the tag
(setq dp-agenda-custom-commands-knowledgebase
      '(("f"
         "File store"
         tags
         "knowledgebase"
         ((org-agenda-prefix-format "  ")
          (org-agenda-sorting-strategy '(alpha-up))))))

(defun dp-agenda-knowledgebase ()
  "Open the knowledgebase agenda"
  (interactive)
  (let* ((knowledgebase-path (file-name-concat org-roam-directory
                                               "20230619210159-knowledgebase.org"))
         (org-agenda-files (list knowledgebase-path))
         (org-agenda-custom-commands dp-agenda-custom-commands-knowledgebase))
    (org-agenda nil "f")
    (dp-define-key-org-agenda-knowledgebase-open)
    (dp-define-key-counsel-knowledgebase-open)))

(general-def 'doom-leader-notes-map
  "K" #'dp-agenda-knowledgebase)


;; ;; Why doesn't the `use-package!' version work?
;; (use-package! evil-org
;;   :general
;;   (:keymaps 'evil-org-mode-map
;;    "g b" #'outline-up-heading))
(after! evil-org
  (general-def 'motion evil-org-mode-map
    "g b" #'outline-up-heading
    "g j" #'outline-next-heading
    "g k" #'outline-previous-heading)
  ;; The global `RET' -> `evil-last-non-blank' rebinding shadows Org's DWIM
  ;; behavior, so restore it in Org buffers.
  (general-def '(normal motion) evil-org-mode-map
    "RET" #'+org/dwim-at-point))

;; ;; https://fuco1.github.io/2019-02-02-Org-mode-and-google-calendar-sync.html
;; (use-package org-gcal
;;   :after org
;;   :config
;;   (setq org-gcal-client-id "647603884391-2ljnnlbqocg6ub4glfod475og1atndhr.apps.googleusercontent.com"
;;         org-gcal-client-secret "7pTkJSrjULYw0Fx16VvPknnj"
;;         org-gcal-file-alist '(("dpritchard@novisci.com" . "~/Dev/org/gcal-work.org"))
;;         org-gcal-header-alist '(("dpritchard@novisci.com" . "#+PROPERTY: TIMELINE_FACE \"pink\"\n"))
;;         org-gcal-auto-archive nil
;;         org-gcal-notify-p nil)
;;   (add-hook 'org-agenda-mode-hook 'org-gcal-fetch)
;;   (add-hook 'org-capture-after-finalize-hook 'org-gcal-fetch)
;;   ;; https://www.reddit.com/r/emacs/comments/cdei4p/failed_to_download_gnu_archive_bad_request
;;   (setq gnutls-algorithm-priority "NORMAL:-VERS-TLS1.3"))

(use-package org-mru-clock
  :custom
  (org-mru-clock-how-many 30 "Increase the number of clock entries to look up")
  (org-mru-clock-completing-read #'ivy-completing-read "Use Ivy for completion")
  :general
  (:keymaps 'doom-leader-notes-map
   :wk-full-keys nil
   "h" '(:prefix-command org-mru-clock-map :which-key "org-mru-clock"))
  ('org-mru-clock-map
   :wk-full-keys nil
   "a" 'org-mru-clock-add-note
   "h" 'org-mru-clock-to-history
   "i" 'org-mru-clock-in
   "n" 'org-mru-clock-show-narrowed
   "g" 'org-mru-clock-goto
   "s" 'org-mru-clock-select-recent-task)
  ;; :config
  ;; (add-hook 'minibuffer-setup-hook #'org-mru-clock-embark-minibuffer-hook)
  )

;; ;; https://github.com/atheriel/org-clock-csv
;; (use-package! org-clock-csv)
(load "~/Dev/org-clock-csv/org-clock-csv.el")

(after! org
  (setq org-roam-directory (expand-file-name "~/Dev/org-roam")
        dp-knowledgebase-path (expand-file-name "20230619210159-knowledgebase.org"
                                                org-roam-directory))
  (org-roam-db-autosync-mode))

(load! "lisp/org-effort/org-effort.el")
(general-def 'motion org-mode-map
    "SPC m m" #'dp-org-set-effort)

(defun dp-popup-knowledgebase ()
  "Open knowledgebase in a popup buffer"
  (interactive)
  (+popup-buffer (get-buffer "20230619210159-knowledgebase.org")))

;; (general-def 'doom-leader-notes-map
;;   "K" #'dp-popup-knowledgebase)

(general-def 'doom-leader-notes-map
  "k" #'dp-knowledgebase-read)

(defun dp-org-set-property-id ()
  "Creates a new Org ID and sets the corresponding property"
  (interactive)
  (org-set-property "ID" (org-id-get-create)))


;; org-roam --------------------------------------------------------------------

(load! "lisp/org-utilities/org-create-inactive-timestamp-now.el")
(load! "lisp/org-roam-utilities/org-roam-utilities.el")

(general-def 'doom-leader-notes-map
  "i" #'dp-capture-knowledgebase)

;; (use-package! org-roam
;;   :after (org)

;;   :config

;;   ;; TODO: add `%^{CREATED_BY}p' property
;;   (add-to-list 'org-roam-capture-templates
;;                `("k"
;;                  "knowledgebase"
;;                  entry
;;                  ;; (file ,(expand-file-name (file-name-concat org-directory
;;                  ;;                                            "capture-template-knowledgebase.txt")))
;;                  "* ${title}%?
;; :PROPERTIES:
;; :CREATION_TIMESTAMP: %U
;; :END:"
;;                  :target (file ,(file-name-concat org-roam-directory
;;                                                   "20230619210159-knowledgebase.org"))
;;                  ))
;;   )

;; (add-hook 'org-capture-prepare-finalize-hook 'nom/org-roam-capture-create-id)

;; (defun nom/org-roam-capture-create-id ()
;;   "Create id for captured note and add it to org-roam-capture-template."
;;   (when (and (not org-note-abort)
;;              (org-roam-capture-p))
;;     (org-roam-capture--put :id (org-id-get-create))))

;; (org-set-property "ID" (org-id-get-create))


;; anki-editor -----------------------------------------------------------------

;; Org files are the source of truth for cards; edits made inside Anki are not
;; pulled back. Math is exported as MathJax (\( \) / \[ \]) so it renders on
;; every client, including phones. Commutative diagrams go through Anki's
;; LaTeX-image mode instead: wrap them in a raw HTML export block (snippet key
;; `ankicd') so the [$$]...[/$$] source reaches Anki untouched.
;;
;; The package has no autoloads, so list the commands to defer loading.
;; `anki-editor-mode' is not enabled from a hook because enabling it pings
;; AnkiConnect, which errors whenever Anki desktop is not running.
(use-package! anki-editor
  :commands (anki-editor-mode
             anki-editor-insert-note
             anki-editor-push-notes
             anki-editor-push-new-notes
             anki-editor-push-note-at-point
             anki-editor-delete-note-at-point
             anki-editor-gui-browse)
  :config
  (setq anki-editor-latex-style 'mathjax
        anki-editor-org-tags-as-anki-tags t))

(defvar dp-anki-directory (expand-file-name "~/Dev/org/anki/")
  "Directory whose org files hold every Anki card.")

;; One command for the whole collection, so a study session ends with a single
;; push no matter how many deck files were touched. `org-map-entries' accepts a
;; list of files as its scope, and anki-editor skips notes whose ANKI_NOTE_HASH
;; matches their content, so pushing every file costs only the changed notes.
;; Files already open are read from their buffers, unsaved edits included, and
;; anki-editor saves every buffer whose IDs or hashes it rewrites.
(defun dp-anki-push-all ()
  "Push new and changed notes from every org file in `dp-anki-directory'."
  (interactive)
  (require 'anki-editor)
  (anki-editor-push-notes
   (directory-files dp-anki-directory t "\\`[^.#].*\\.org\\'")))

;; `SPC m a' would be the natural Anki prefix but Doom gives it to attachments,
;; so the cards commands live under C.
(map! :after org
      :map org-mode-map
      :localleader
      (:prefix ("C" . "anki cards")
       "p" #'dp-anki-push-all
       "P" #'anki-editor-push-note-at-point
       "n" #'anki-editor-insert-note
       "d" #'anki-editor-delete-note-at-point
       "b" #'anki-editor-gui-browse))


;; switch workspace shortcuts --------------------------------------------------

(defun dp-workspace-switch-config ()
  "Switch to the org workspace and maximize gtd.org"
  (interactive)
  (let ((+workspaces-switch-project-function
         (lambda (_)
           (progn (find-file (expand-file-name "~/.doom.d/config.el"))
                  (doom/window-maximize-buffer)))))
    (+workspaces-switch-to-project-h (expand-file-name "~/.doom.d"))))

(defun dp-workspace-switch-org ()
  "Switch to the org workspace and maximize gtd.org"
  (interactive)
  (let ((+workspaces-switch-project-function
         (lambda (_)
           (progn (find-file (expand-file-name "~/Dev/org/gtd.org"))
                  (doom/window-maximize-buffer)))))
    (+workspaces-switch-to-project-h (expand-file-name "~/Dev/org"))))

(defun dp-workspace-switch-pw ()
  "Switch to the pw workspace, creating it if needed, and show the pw file.
Creating the workspace under its final name directly is preferable to going
through `+workspaces-switch-to-project-h' and renaming afterwards:
treemacs-persp creates a \"Perspective <name>\" treemacs workspace on a
0.1s timer after each perspective switch, and the gpg passphrase prompt for
the pw file gives that timer time to fire under the interim name.  A rename
after that leaves a treemacs workspace behind under the old name or, with
the stock rename hook, duplicates the new one on every switch.  See
`dp-treemacs-persp--on-perspective-rename'."
  (interactive)
  (+workspace-switch "pw" t)
  (find-file (expand-file-name "~/Documents/pw.gpg"))
  (doom/window-maximize-buffer))

(general-def 'doom-leader-workspace-map
  "c" #'dp-workspace-switch-config
  "o" #'dp-workspace-switch-org
  "p" #'dp-workspace-switch-pw)


;; projectile ------------------------------------------------------------------

;; add projectile keybinds to "i" and "d" to mirror the "buffer" versions of
;; these, and move the functions currently bound to those keys to "I" and "D".
;; These changes overwrite the original binding of "D", which by default is
;; bound to `+default/discover-projects' (there is no original binding to "I").
(use-package! projectile
  :general
  (:keymaps 'doom-leader-project-map
   :wk-full-keys nil
   "i" '(projectile-ibuffer :which-key "Ibuffer in project")
   "d" '(projectile-find-dir :which-key "Dired open in project")
   "I" '(projectile-invalidate-cache :which-key "Invalidate project cache")
   "D" '(projectile-remove-known-project :which-key "Remove known project")))

;; Disable projectile's file-list caching (Doom defaults to 'persistent), so
;; project file searches always reflect the current state of the repo.
(setq projectile-enable-caching nil)

;; Discover git worktrees (each carries a .git file, so projectile treats it
;; as its own project) from the central worktree dir. Depth 1 = the flat
;; `repo_branch' dirs are immediate children. Deferred with `after!' because
;; projectile is lazy-loaded, so the variable is unbound at startup.
(after! projectile
  (add-to-list 'projectile-project-search-path '("~/Worktrees/" . 1)))

;; Note that setting `evil-respect-visual-line-mode' here doesn't work and has
;; to be performed before `evil' is loaded, hence it has been placed in init.el.
;; https://www.reddit.com/r/DoomEmacs/comments/nzpfy1/comment/h1r9bpa/
(use-package! evil
  :custom
  (evil-disable-insert-state-bindings t)
  (evil-move-beyond-eol t))

(use-package! avy
  :custom
  (avy-all-windows t)
  :general
  (:keymaps 'evilem-map
   "g" #'avy-goto-line))

;; set the ace-window keys to the home row, and give `ace-window' the keybinding
;; that was originally assigned to `doom/window-enlargen' (and find an unused
;; binding for that function)
(general-def 'evil-window-map
  "o" #'ace-window
  "e" #'doom/window-enlargen)
(after! ace-window
  (setq aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)
        aw-background nil
        aw-dispatch-always t))

;; adding the symbol `tramp-own-remote-path' adds the PATHs used by the remote
;; user to the search path. See
;; https://www.gnu.org/software/tramp/#Remote-programs for details.
(use-package! tramp
  :config
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

;; (use-package! undo-tree
;;   :config
;;   (global-undo-tree-mode))

;; ;; highlight both files and directories in treemacs based on their git status
;; (setq +treemacs-git-mode 'deferred)
;; (setq doom-themes-treemacs-theme "doom-atom")
;; (setq doom-themes-treemacs-theme "doom-colors")
(defun dp-treemacs-persp--on-perspective-rename (_persp old-name new-name)
  "Rename the treemacs workspace for perspective OLD-NAME to NEW-NAME.
Used in place of `treemacs-persp--on-perspective-rename'.  Two cases need
explicit handling here.  When no workspace exists yet for OLD-NAME -- a
perspective renamed before treemacs-persp's post-switch timer has created
one -- nothing is done; calling `treemacs-do-rename-workspace' with a nil
workspace would instead open an interactive \"Rename:\" prompt from inside
a hook.  When a workspace for NEW-NAME already exists, the old one is dropped
rather than renamed; renaming regardless would leave two workspaces with the
same name, and treemacs only ever finds the first, so the duplicates pile up
in the persist file."
  (let ((old-ws (treemacs--find-workspace-by-name
                 (treemacs-persp--format-workspace-name old-name)))
        (new-ws-name (treemacs-persp--format-workspace-name new-name)))
    (when old-ws
      (if (treemacs--find-workspace-by-name new-ws-name)
          ;; Falls through to a rename only when this is the last workspace,
          ;; which treemacs refuses to remove.
          (unless (eq 'success (car-safe (treemacs-do-remove-workspace
                                          (treemacs-workspace->name old-ws))))
            (treemacs-do-rename-workspace old-ws new-ws-name))
        (treemacs-do-rename-workspace old-ws new-ws-name)))))

(defun dp-treemacs-prune-workspaces ()
  "Drop treemacs workspaces that duplicate an earlier name or whose projects
are all gone, then persist.  Treemacs itself never removes either kind: it
only ever looks up the first workspace of a given name, and killing a
perspective leaves its workspace in place, so a deleted worktree's
workspace stays in the persist file until something removes it.  Remote
project paths are assumed to exist, so they are never pruned."
  (interactive)
  (require 'treemacs)
  (treemacs--maybe-load-workspaces)
  (let* ((current (treemacs-current-workspace))
         (seen nil)
         (keep nil)
         (dropped nil))
    (dolist (ws treemacs--workspaces)
      (let ((name (treemacs-workspace->name ws))
            (projects (treemacs-workspace->projects ws)))
        (if (or (member name seen)
                (and projects
                     (cl-every (lambda (project)
                                 (let ((path (treemacs-project->path project)))
                                   (and (not (file-remote-p path))
                                        (not (file-exists-p path)))))
                               projects)))
            (push ws dropped)
          (push name seen)
          (push ws keep))))
    (setq treemacs--workspaces (nreverse keep))
    (unless (memq current treemacs--workspaces)
      (setf (treemacs-current-workspace)
            (or (treemacs--find-workspace-by-name (treemacs-workspace->name current))
                (car treemacs--workspaces))))
    (treemacs--persist)
    (treemacs--invalidate-buffer-project-cache)
    (treemacs-run-in-every-buffer
     (when (memq (treemacs-current-workspace) dropped)
       (treemacs--rerender-after-workspace-change)))
    (dolist (ws dropped)
      (run-hook-with-args 'treemacs-delete-workspace-functions ws))
    (message "Pruned %d treemacs workspace(s); %d remain"
             (length dropped) (length treemacs--workspaces))))

(after! treemacs-persp
  (advice-add 'treemacs-persp--on-perspective-rename
              :override #'dp-treemacs-persp--on-perspective-rename))

(after! treemacs
  (general-def 'evil-treemacs-state-map
  "C-=" #'text-scale-increase
  "C--" #'text-scale-decrease)
  (setq doom-themes-treemacs-theme "doom-colors")
  ;; https://github.com/Alexander-Miller/treemacs/issues/228#issuecomment-403585786
  (define-key treemacs-mode-map [mouse-1] #'treemacs-single-click-expand-action))

(general-def
  "M-{" #'er/expand-region
  "M-}" #'er/contract-region
  "M-O" #'er/mark-defun
  "M-P" #'er/mark-paragraph
  "s-o" #'er/mark-outside-pairs
  "s-i" #'er/mark-inside-pairs)


(use-package! smartparens
  :config
  (add-hook 'prog-mode-hook #'turn-on-smartparens-strict-mode)
  (add-hook 'comint-mode-hook #'turn-on-smartparens-mode)
  (add-hook 'text-mode-hook #'turn-on-smartparens-mode))

(use-package! evil-smartparens
  :config
  (add-hook 'smartparens-enabled-hook #'evil-smartparens-mode)
  ;; `evil-sp-override' overwrites `exchange-point-and-mark's keybinding of "o",
  ;; so let's restore that and give it a new keybinding
  :general
  ('visual
   "o" #'exchange-point-and-mark
   "C-M-o" #'evil-sp-override))

(defvar +evil--delete-char-keep-kill nil
  "When non-nil, `+evil--delete-char-register' leaves the register alone.")

(defun +evil--delete-char-register (register)
  "Return the register a single-character delete should use.
REGISTER is the one given explicitly, as in \"ax, and is honored when non-nil.
Otherwise this is the black hole register, which keeps the character out of
the kill ring and (since kills are synced to it) the system clipboard. Visual
state is exempt because \"x\" there runs these same commands but deletes the
whole selection, where it should save the text just as \"d\" does."
  (or register
      (unless (or +evil--delete-char-keep-kill (evil-visual-state-p))
        ?_)))

(defadvice! +evil-delete-char-to-black-hole-a (fn beg end &optional type register &rest args)
  "Send the character deleted by \"x\" to the black hole register.
See `+evil--delete-char-register' for which register is chosen.

Advising the commands is preferred to rebinding \"x\" because
`evil-smartparens' and `evil-org' each install their own \"x\" binding in a
minor mode map, which would shadow a binding made in the normal state map."
  :around '(evil-delete-char evil-sp-delete-char)
  (apply fn beg end type (+evil--delete-char-register register) args))

(defadvice! +evil-org-delete-char-to-black-hole-a (fn count beg end &optional type register &rest args)
  "Send the character deleted by \"x\" in Org buffers to the black hole register.
This is separate from `+evil-delete-char-to-black-hole-a' because
`evil-org-delete-char' takes a leading COUNT argument."
  :around #'evil-org-delete-char
  (apply fn count beg end type (+evil--delete-char-register register) args))

(defadvice! +evil-sp-substitute-keep-kill-a (fn &rest args)
  "Let \"s\" keep saving the replaced character, as `evil-substitute' does.
`evil-sp-substitute' is implemented in terms of `evil-sp-delete-char', so
without this it would behave differently from \"s\" in non-strict buffers."
  :around #'evil-sp-substitute
  (let ((+evil--delete-char-keep-kill t))
    (apply fn args)))

;; the "Smartparens config" section of
;; ~/.emacs.d/modules/config/default/config.el has a section that calls
;; `sp-pair' for the (), [], and {} pairs with an argument to `:unless' that has
;; the effect of preventing the closing part of a pair from being inserted
;; before a word or another one of the same opening pair. The following commands
;; undoes those changes.
(sp-pair "(" nil :unless nil)
(sp-pair "[" nil :unless nil)
(sp-pair "{" nil :unless nil)

;; TODO move this into a smartparens block.  See https://github.com/Fuco1/.emacs.d/blob/master/files/smartparens.el
(general-def
  "s-d" 'sp-down-sexp
  "s-D" 'sp-backward-down-sexp
  "s-a" 'sp-beginning-of-sexp
  "s-e" 'sp-end-of-sexp
  "s-f" 'sp-up-sexp
  "s-F" 'sp-backward-up-sexp
  "C-M-t" 'sp-transpose-sexp
  "s-W" 'sp-kill-sexp
  "s-w" 'sp-copy-sexp
  "s-x" 'sp-unwrap-sexp
  "s-X" 'sp-backward-unwrap-sexp
  "s-g" 'sp-forward-slurp-sexp
  "s-G" 'sp-backward-slurp-sexp
  "s-v" 'sp-forward-barf-sexp
  "s-V" 'sp-backward-barf-sexp
  "s-q" 'sp-forward-whitespace
  "s-s" 'sp-split-sexp
  "s-S" 'sp-join-sexp
  "s-r" 'sp-rewrap-sexp)


;; deadgrep --------------------------------------------------------------------

(use-package! deadgrep)


;; helpful ---------------------------------------------------------------------

(setq find-function-C-source-directory "~/Documents/software/emacs")


;; comint ----------------------------------------------------------------------

;; customize comint (command interpreter) settings, as described in the ESS
;; manual, section 4.3
(eval-after-load "comint"
   '(progn
      ;; (define-key comint-mode-map [up]
      ;;   'comint-previous-matching-input-from-input)
      ;; (define-key comint-mode-map [down]
      ;;   'comint-next-matching-input-from-input)
      ;; ;; also recommended for ESS use --
      (setq comint-scroll-to-bottom-on-output 'others)
      (setq comint-scroll-show-maximum-output t)
      ;; ;; somewhat extreme, almost disabling writing in *R*, *shell* buffers above prompt:
      ;; (setq comint-scroll-to-bottom-on-input 'this)
      ))

(general-def 'normal 'comint-mode-map
  "RET" #'comint-send-input)

(general-def 'insert 'comint-mode-map
  [up] nil ; previously `comint-previous-input'
  [down] nil) ; previously `comint-next-input'

(defvar +shell--popup-buffer nil
  "Most recent popup shell buffer cached by `dp-+shell/toggle'.")

(defun +shell--process-sentinel (process event)
  "Close popup window when shell process exits"
  (when (memq (process-status process) '(exit signal))
    (when-let* ((buf (process-buffer process))
                ;; Only close if this buffer is our cached popup buffer
                ((eq buf +shell--popup-buffer))
                (win (get-buffer-window buf 'visible)))
      (quit-restore-window win nil)
      (setq +shell--popup-buffer nil))))

;;;###autoload
(defun dp-+shell/toggle (&optional arg)
  "Toggle a bottom popup `shell' in the project root.

* If the popup is visible **and selected**, hide it (`quit-window`).
* Otherwise show it, creating the buffer if necessary.
* With `C-u` (\\[universal-argument]) always make a *fresh* shell
  in the current directory instead of re‑using the cached one."
  (interactive "P")
  (let* ((project-root (or (doom-project-root) default-directory))
         (bufname      (format "*doom:shell-popup:%s*" project-root))
         (buf          (get-buffer bufname))
         (win          (and buf (get-buffer-window buf 'visible))))
    (cond
     ;; ─────────────────────────────────────────────────────────────── hide ──
     ((and win (eq (selected-window) win))
      (quit-window nil win))                 ;closes side‑window & leaves layout
     ;; ─────────────────────────────────────────────────────────────── show ──
     (t
      (unless (and buf (buffer-live-p buf)
                   (get-buffer-process buf)  ; Check if process is still alive
                   (not arg))
        ;; (re)create the buffer
        (let ((default-directory project-root))
          (setq buf (shell bufname)))        ;Comint‑based shell
        (with-current-buffer buf
          (doom-mark-buffer-as-real-h)       ;so Doom won’t auto‑GC it
          ;; Close window when shell process exits (e.g., Ctrl-d)
          (when-let ((proc (get-buffer-process buf)))
            (set-process-sentinel proc #'+shell--process-sentinel))))
      (setq +shell--popup-buffer buf)
      ;; display‑buffer‑in‑side‑window provides automatic slot/size handling
      (pop-to-buffer
       buf
       '((display-buffer-reuse-window
          display-buffer-in-side-window)
         (side . bottom) (slot . 1)
         (window-height . 0.3)
         (select . t)))))))                  ;stay in the shell window

;;; ---------------------------------------------------------------------------
;;; Key binding – “Shell (popup)” appears under  SPC o c
;;; ---------------------------------------------------------------------------
(map! :leader
      (:prefix "o"                      ; already labelled "open" by Doom
       :desc "Shell (popup)" "c" #'dp-+shell/toggle))


;; magit -----------------------------------------------------------------------

;; Doom enables the overlong-summary-line check (with a 50-char limit), which
;; makes magit prompt before finishing a commit. Drop it so the length never
;; prompts; keep the check for a missing blank line after the summary.
(after! git-commit
  (setq git-commit-style-convention-checks '(non-empty-second-line)))

(defun dp-magit-read-worktree-directory-fullname (prompt commit)
  "Read a worktree directory under `magit-read-worktree-offsite-directory'.
Like `magit-read-worktree-directory-offsite', but the flat-name prefix is
the FULL name of the repository's main worktree directory, never truncated
at the first underscore.  The prefix is derived from the common git
directory, so it is identical no matter which worktree this is called from
\(and never accumulates when creating a worktree from within a worktree).
The suffix is COMMIT -- whatever revision Magit is checking out, be it a
local or remote branch, a tag, or a raw commit -- with slashes replaced by
dashes.  Only when COMMIT is nil does it fall back to a temporary name."
  (mkdir magit-read-worktree-offsite-directory t)
  (let* ((common (magit-git-string "rev-parse" "--path-format=absolute"
                                   "--git-common-dir"))
         (repo (if common
                   (file-name-nondirectory
                    (directory-file-name (file-name-directory common)))
                 (file-name-nondirectory (directory-file-name default-directory))))
         (prefix (concat repo "_")))
    (read-directory-name
     prompt magit-read-worktree-offsite-directory nil nil
     (if commit
         (concat prefix (string-replace "/" "-" commit))
       (file-name-nondirectory
        (make-temp-name (expand-file-name prefix magit-read-worktree-offsite-directory)))))))

(defun dp-magit-worktree--suppress-visit (orig &rest args)
  "Call ORIG with `magit-diff-visit-directory' disabled.
Advice (`:around') for the worktree-creation commands, which end by visiting
the new worktree via `magit-diff-visit-directory'.  That visit repoints the
window in the *current* workspace at the new worktree's buffers, making the
parent workspace appear to have switched branches.  Suppressing it leaves
the parent workspace untouched; `dp-magit-worktree--open-in-workspace' then
handles all navigation by opening the worktree in its own workspace."
  (cl-letf (((symbol-function 'magit-diff-visit-directory) #'ignore))
    (apply orig args)))

(defun dp-magit-worktree--open-in-workspace (directory &rest _)
  "Register the new worktree DIRECTORY and open it in its own workspace.
Used as `:after' advice on the worktree-creation commands, which by default
drop you into the new worktree via `magit-diff-visit-directory' in the
current workspace (suppressed by `dp-magit-worktree--suppress-visit') --
bypassing `projectile-switch-project', so the worktree is neither registered
with projectile (won't appear in `SPC p p') nor given its own workspace
\(you stay in the workspace you created it from).  This registers it, and when
workspaces are active switches into a dedicated workspace -- named after the
full worktree dir -- showing the worktree's Magit status instead of the
usual find-file prompt.  DIRECTORY is the first argument of both
`magit-worktree-checkout' and `magit-worktree-branch'; trailing args
are ignored."
  (when (and (bound-and-true-p projectile-mode) (stringp directory))
    (let ((dir (file-name-as-directory (expand-file-name directory))))
      (when (file-directory-p dir)
        (projectile-add-known-project dir)
        (when (and (bound-and-true-p persp-mode)
                   (fboundp '+workspaces-switch-to-project-h))
          (let ((+workspaces-switch-project-function
                 (lambda (root)
                   (magit-status-setup-buffer root)
                   ;; A fresh workspace opens on the Doom dashboard; drop it so
                   ;; the worktree's Magit status buffer is the only window.
                   (delete-other-windows)))
                (current-prefix-arg nil))
            (+workspaces-switch-to-project-h dir)))))))

(defun dp-magit-worktree--workspace-name-for (root)
  "Return the name of the workspace whose project is ROOT, or nil.
Workspaces opened for a project store its root in the `+workspace-project'
persp parameter (set by `+workspaces-switch-to-project-h' to the root's
`file-truename'), so this matches on that -- robust to workspace renames and
to the name-uniquifying Doom does on collisions, unlike matching by name.
Compares resolved truenames as strings rather than with `file-equal-p' so it
still matches after the worktree directory has been deleted (`file-equal-p'
stats the files, which no longer exist), and regardless of symlinks or
trailing slashes."
  (let ((root (file-name-as-directory (file-truename root))))
    (cl-find-if
     (lambda (name)
       (let* ((ws (+workspace-get name t))
              (proot (and ws (persp-parameter '+workspace-project ws))))
         (and proot
              (string= root (file-name-as-directory (file-truename proot))))))
     (+workspace-list-names))))

(defun dp-magit-worktree--under-p (path root)
  "Return non-nil if PATH is ROOT or lies inside it, comparing truenames.
Remote paths never match: resolving their truename could open a connection."
  (and (not (file-remote-p path))
       (let ((root (file-name-as-directory (file-truename root)))
             (path (file-name-as-directory (file-truename path))))
         (string-prefix-p root path))))

(defun dp-magit-worktree--cleanup-on-delete (worktree &rest _)
  "After deleting WORKTREE, drop the Emacs state that still points at it.
`magit-worktree-delete' handles the git side (prune, and returning to the
primary worktree's status when you delete the one you are in) but leaves
behind everything Emacs accumulated while you worked in the worktree.
WORKTREE is the first argument of `magit-worktree-delete'.  This removes:

- The projectile known-project entry.  `projectile-remove-known-project'
  matches by exact string and projectile stores roots abbreviated, so the
  path is abbreviated to match.
- The lsp-mode session folder (persisted in `lsp-session-file'), so the
  folder list does not accumulate dead roots.  Running servers need nothing:
  Doom sets `lsp-keep-workspace-alive' to nil, so they exit once the
  workspace kill below closes their last buffer.
- Any treemacs workspace whose projects all live inside the worktree.
  `+treemacs/toggle' creates one such workspace per perspective, and killing
  the perspective only kills the treemacs buffer -- the workspace object
  stays in `treemacs--workspaces' and gets persisted on exit.  Matched by
  project path rather than perspective name so it survives renames.
- `recentf-list' entries under the worktree.
- The persp workspace, found by its project root rather than its name (see
  `dp-magit-worktree--workspace-name-for'); `+workspace/kill' switches away
  first when it is the current workspace.  Done last so the buffers (and
  their lsp servers and R processes) are still around for the steps above."
  (when (stringp worktree)
    (let* ((dir (file-name-as-directory (expand-file-name worktree)))
           (under-p (lambda (path) (dp-magit-worktree--under-p path dir))))
      (when (bound-and-true-p projectile-mode)
        (projectile-remove-known-project (abbreviate-file-name dir)))
      (when (and (featurep 'lsp-mode)
                 (member (lsp-f-canonical dir) (lsp-session-folders (lsp-session))))
        (lsp-workspace-folders-remove dir))
      (when (featurep 'treemacs)
        (dolist (ws (copy-sequence treemacs--workspaces))
          (let ((projects (treemacs-workspace->projects ws)))
            (when (and projects
                       (cl-every (lambda (project)
                                   (funcall under-p (treemacs-project->path project)))
                                 projects))
              ;; Returns `only-one-workspace' rather than erroring when this
              ;; is the last workspace; nothing to do in that case.
              (treemacs-do-remove-workspace (treemacs-workspace->name ws))))))
      (when (boundp 'recentf-list)
        (setq recentf-list (cl-remove-if under-p recentf-list)))
      (when (and (bound-and-true-p persp-mode) (fboundp '+workspace/kill))
        (when-let ((ws-name (dp-magit-worktree--workspace-name-for dir)))
          (+workspace/kill ws-name))))))

(use-package! magit

  :general
  (:keymaps 'doom-leader-git-map
   :wk-full-keys nil
   "w" '(magit-worktree :which-key "Git Worktrees"))

  :config
  ;; Don't query for confirmation when the summary line is too long
  (delete 'overlong-summary-line git-commit-style-convention-checks)
  ;; Load the worktree library eagerly so its defcustoms exist (and thus our
  ;; overrides in the `after! magit-worktree' block below take effect) and the
  ;; worktrees status section is available, without waiting for the first
  ;; worktree command.
  (require 'magit-worktree))

;; Release tags ----------------------------------------------------------------
;; `magit-tag-release' parses every tag matching `magit-release-tag-regexp' with
;; `version-to-list', which signals on any suffix that is not listed in
;; `magit-tag-version-regexp-alist'. The stock regexp accepts an arbitrary
;; "-word" suffix, so a single non-release tag such as "185-pre-stack" aborts
;; the whole command. Only admitting the suffixes the alist can parse keeps the
;; two in agreement, and such tags are simply not treated as releases.
(after! magit-tag
  (setq magit-release-tag-regexp
        (rx bos
            (group-n 1 (? (or (seq "v" (? "ersion")) (seq "r" (? "elease")))
                          (? (any "-_/"))))
            (group-n 2 (+ digit) (* "." (+ digit))
                       (? (? (any "-._+"))
                          (or "snapshot" "alpha" "beta" "pre" "rc")
                          (? ".")
                          (? (+ digit) (* "." (+ digit)))))
            eos)))

;; Worktrees -------------------------------------------------------------------
;; These settings key off `magit-worktree', NOT `magit': the variables below are
;; defcustoms defined in magit-worktree.el, which loads lazily. Setting them from
;; magit's :config runs *before* that file loads, so the defcustom defaults
;; clobber our values (that is why worktrees kept landing in ~/Dev via the
;; `sibling' default). Running after magit-worktree loads guarantees ours win.
(after! magit-worktree
  ;; Put all worktrees in one flat, predictable place, named `repo_branch'
  ;; (repo prefix comes from `dp-magit-read-worktree-directory-fullname', above,
  ;; so the full repo name is preserved -- no underscore truncation).
  (setq magit-read-worktree-directory-function
        #'dp-magit-read-worktree-directory-fullname
        magit-read-worktree-offsite-directory (expand-file-name "~/Worktrees/"))
  ;; Show live worktrees in the status buffer (jump with RET, delete with k).
  ;; Placed just after the stashes section; move the anchor to reposition.
  (magit-add-section-hook 'magit-status-sections-hook
                          #'magit-insert-worktrees
                          #'magit-insert-stashes
                          'append)
  ;; A freshly created worktree: keep the parent workspace where it is (the
  ;; built-in `magit-diff-visit-directory' call would repoint it at the new
  ;; worktree), then register the worktree with projectile and open it in its
  ;; own workspace (see `dp-magit-worktree--open-in-workspace' for why).
  (advice-add 'magit-worktree-checkout :around #'dp-magit-worktree--suppress-visit)
  (advice-add 'magit-worktree-branch   :around #'dp-magit-worktree--suppress-visit)
  (advice-add 'magit-worktree-checkout :after #'dp-magit-worktree--open-in-workspace)
  (advice-add 'magit-worktree-branch   :after #'dp-magit-worktree--open-in-workspace)
  ;; Deleting a worktree: also drop its projectile, lsp, treemacs and recentf
  ;; state and kill its workspace.
  (advice-add 'magit-worktree-delete :after #'dp-magit-worktree--cleanup-on-delete))

;; A guide for setting up forge:
;; https://gist.github.com/Azeirah/542f1db12e3ef904abfc7e9c2e83310e
(after! auth-source
  (setq auth-sources '("~/.authinfo")))


;; ESS -------------------------------------------------------------------------

(defun dp-inferior-ess-setup ()
  ;; Strip OSC 8 hyperlink sequences (only when present)
  ;; Note: ansi-color-process-output is already in comint-output-filter-functions
  (add-hook 'comint-preoutput-filter-functions
            (lambda (string)
              ;; Fast check: only run regex if string contains "]8;;"
              (if (string-match-p "\\]8;;" string)
                  (replace-regexp-in-string
                   "\e\\]8;;[^\e]*\e\\\\\\([^\e]*\\)\e\\]8;;\e\\\\"
                   "\\1"
                   string)
                string))  ; Return unchanged if no OSC sequences
            nil t)

  (smartparens-mode 1))
(add-hook 'inferior-ess-mode-hook 'dp-inferior-ess-setup)

;; TODO: see https://github.com/emacs-ess/ESS/issues/1137 for a possible config
;; tweak?

(defun ess-r-package-root (&optional dir)
  "Return the path of the current package as a string."
  (plist-get (ess-r-package-info dir) :root))

(defun dp-renv-root (&optional dir)
  "Return the nearest directory at or above DIR containing renv.lock, or nil."
  (locate-dominating-file (or dir default-directory) "renv.lock"))

;; FIXME: does this work for a remote process?
(defun dp-r-startup-directory (&optional dir)
  "Return the directory an R process should start in.
Prefer the renv root, since the startup directory decides which
.Rprofile (and hence which renv library) is activated. Fall back to
the R package root, then the projectile project root."
  (or (dp-renv-root dir)
      (ess-r-package-root dir)
      (projectile-project-root dir)))

(defun dp-renv-lock-r-version (dir)
  "Return the major.minor R version pinned in DIR's renv.lock, or nil."
  (let ((lock (expand-file-name "renv.lock" dir)))
    (when (file-readable-p lock)
      (ignore-errors
        (let* ((data (with-temp-buffer
                       (insert-file-contents lock)
                       (json-parse-buffer :object-type 'alist)))
               (ver (alist-get 'Version (alist-get 'R data))))
          (when (stringp ver)
            (string-join (seq-take (split-string ver "\\.") 2) ".")))))))

(defun dp-ess-r-check-renv-version ()
  "Warn if the running R's major.minor differs from the renv.lock pin.
Meant for `ess-r-post-run-hook', where `default-directory' is the
process's startup directory."
  (when-let* ((root (dp-renv-root default-directory))
              (want (dp-renv-lock-r-version root))
              (have (car (ess-get-words-from-vector
                          "paste0(R.version$major, '.', R.version$minor)\n"))))
    (let ((have-mm (string-join (seq-take (split-string have "\\.") 2) ".")))
      (unless (string= want have-mm)
        (display-warning
         'ess
         (format "renv.lock in %s pins R %s but this process is R %s (is direnv active for this buffer?)"
                 (abbreviate-file-name root) want have))))))

(after! ess

  (setq ess-style 'RStudio                                     ; set the indentation style to mimic RStudio's
        ess-indent-with-fancy-comments nil                     ; always indent comments to current code depth
        ess-plain-first-buffername nil                         ; name the first R process R:1 for consistency
        ess-auto-width 'window                                 ; synchronize R's "width" option to the window width
        ess-roxy-str "#'"                                      ; so Roxygen comments are #' not ##'
        inferior-R-args "--no-restore-data --no-save"          ; command line parameters when starting R
        ess-startup-directory-function #'dp-r-startup-directory ; start R in the renv/package/project root
        ess-ask-for-ess-directory nil)                          ; ...without prompting

  ;; warn when the R version doesn't match the project's renv.lock
  (add-hook 'ess-r-post-run-hook #'dp-ess-r-check-renv-version)

  ;; prevent adding an additional hash to comments (i.e. so that comments are # not ##)
  (add-hook 'ess-mode-hook (lambda () (setq-local comment-add 0)))

  (general-def 'ess-mode-map
    ";" #'ess-insert-assign
    "C-j" #'ess-eval-region-or-line-visibly-and-step)

  ;; this clobbers the keybinding to "C-c C-k" for `ess-force-buffer-current'
  (general-def 'ess-r-mode-map
    "C-S-m" (lambda () (interactive) (insert " %>% "))
    "C-c C-h" #'dp-ess-eval-word
    "C-c C-k" #'dp-ess-str-word)

  (general-def 'inferior-ess-mode-map
    ";" 'ess-insert-assign
    "C-S-m" (lambda () (interactive) (insert " %>% ")))

  ;; (load! "lisp/ess+/ess-history.el")
  (load! "lisp/ess+/ess-utils.el")

  ;; attach a script buffer to its own project's R process rather than to
  ;; whichever process happens to be the only one running
  (advice-add 'ess-request-a-process :around #'dp-ess-request-a-process--prefer-project)
  )

;; R language server.  lsp-mode starts R in the project root, so an renv
;; project's .Rprofile activates its private library, which won't contain
;; `languageserver' and which also overrides R_LIBS_USER.  So: start R with
;; `--no-init-file', record the real user library first, then source the
;; project's .Rprofile ourselves (with its chatter sent to stderr, since
;; stdout is the LSP channel) and append the user library.  The project's
;; own packages still take precedence for completion and go-to-definition.
;;
;; NB: lsp-r.el passes the *value* of this variable to `lsp-stdio-connection'
;; when it loads, so it must be set before then -- `after! lsp-r' is too late.
;; A plain `setq' is fine: the later `defcustom' won't override it.
(setq lsp-clients-r-server-command
      '("R" "--slave" "--no-init-file" "--no-restore" "--no-save" "-e"
        "ulib <- strsplit(Sys.getenv('R_LIBS_USER'), .Platform$path.sep)[[1]]; sink(stderr()); if (file.exists('.Rprofile')) source('.Rprofile'); sink(); .libPaths(c(.libPaths(), ulib)); languageserver::run()"))


;; Like the built-in `r-lintr' checker, but runs lintr from the directory
;; containing `.lintr', so project-level lintr configs are respected.
;; Deferred with `after!' because `flycheck-define-checker' is autoloaded --
;; calling it at top level would drag all of flycheck in at startup.
(after! flycheck
  (flycheck-define-checker r-lintr-project
    "An R syntax and style checker using lintr with project support."
    :command ("R" "--slave" "--no-restore" "--no-save" "-e"
              (eval (concat "library(lintr);"
                            "try(lint(commandArgs(TRUE)"
                            ", cache=" (if flycheck-lintr-caching "TRUE" "FALSE")
                            ", " flycheck-lintr-linters "))"))
              "--args" source)
    :working-directory (lambda (_checker)
                         (or (locate-dominating-file default-directory ".lintr")
                             default-directory))
    :error-patterns
    ((warning line-start (file-name) ":" line ":" column ": style: " (message) line-end)
     (error line-start (file-name) ":" line ":" column ": " (or "error" "warning") ": " (message) line-end))
    :modes (ess-r-mode inferior-ess-r-mode))

  ;; `r-lintr' is replaced by the project-aware checker defined above.
  ;; `org-lint' runs inside the Emacs process on every idle pause, save and
  ;; ESC, which blocks for about a second in a large Org file; run
  ;; `M-x org-lint' by hand instead.
  (setq-default flycheck-disabled-checkers '(r-lintr org-lint))
  (add-to-list 'flycheck-checkers 'r-lintr-project))

;; Shrink "line too long" lints to a short squiggle at the limit instead of
;; underlining the whole line.  Flycheck uses the server's exact range when
;; one is given, so `flycheck-highlighting-mode' cannot do this.  This runs
;; before `flycheck-add-overlay' (which is appended to the same hook) and
;; must return nil so the overlay is still drawn.
(defun dp--flycheck-trim-line-length-lint (err)
  "Narrow ERR to two characters at the line-length limit.  Always return nil."
  (when (equal (flycheck-error-id err) "line_length_linter")
    (let* ((msg (flycheck-error-message err))
           (limit (if (string-match "more than \\([0-9]+\\) characters" msg)
                      (string-to-number (match-string 1 msg))
                    80)))
      (setf (flycheck-error-column err) (1+ limit)
            (flycheck-error-end-line err) (flycheck-error-line err)
            (flycheck-error-end-column err) (+ limit 3))))
  nil)

(after! flycheck
  (add-hook 'flycheck-process-error-functions
            #'dp--flycheck-trim-line-length-lint))


;; Haskell ---------------------------------------------------------------------

(general-def 'haskell-mode-map
  "C-c C-s" #'haskell-interactive-bring)  ; clobbers `haskell-mode-toggle-scc-at-point'

;; ;; TODO: why doesn't this work? It says that `haskell-hoogle' is undefined when using SPC m s
;; (general-def 'haskell-mode-map
;;   "C-c C-s" #'haskell-interactive-bring   ; clobbers `haskell-mode-toggle-scc-at-point'
;;   "SPC m s" #'haskell-hoogle)

; with regards to `turn-off-smartparens-strict-mode': for some reason the `-'
; character gets read as a delimiter so that pressing `-' causes an error. It
; would be nice to fix the root of this issue rather than using this workaround
;
; subword-mode makes word boundaries appear within camel-case words. See
; https://www.gnu.org/software/emacs/manual/html_node/emacs/MixedCase-Words.html
(after! haskell
  (add-hook 'haskell-mode-hook #'subword-mode)
  (add-hook 'haskell-mode-hook #'turn-off-smartparens-strict-mode)
  (load! "lisp/utils/stack-workaround.el"))


;; Dhall -----------------------------------------------------------------------

;; https://docs.dhall-lang.org/howtos/Text-Editor-Configuration.html#emacs
(use-package! dhall-mode
  :hook (dhall-mode . lsp)
  :config
  (setq dhall-use-header-line nil))

;; (after! dhall
;;   (setq dhall-format-at-save nil))


;; AsciiDoc --------------------------------------------------------------------

(add-hook! adoc-mode
  (add-to-list 'auto-mode-alist '("\\.adoc" . adoc-mode))
  (flyspell-mode t))


;; nicer `open-line' ----------------------------------------------------------

(defun open-line-and-indent ()
  "Like `open-line', but with proper indentation."
  (interactive)
  (save-excursion
    (newline-and-indent)))

;; ;; replace `open-line'
;; (global-set-key [remap open-line] #'open-line-and-indent)


;; Python ---------------------------------------------------------------------

(after! python
  (setq python-fill-docstring-style 'pep-257-nn))

;; Configure lsp-mode and lsp-pyright for Python. This is a fallback for files
;; that don't have a direnv setup
(after! lsp-mode
  (setq lsp-pyright-python-executable-cmd "python"
        lsp-pyright-venv-path ".venv"))

;; https://github.com/emacs-lsp/lsp-mode/issues/3390
;; https://emacs.stackexchange.com/questions/13489/how-do-i-get-emacs-to-recognize-my-python-3-virtual-environment
;; https://www.reddit.com/r/emacs/comments/ejc1az/comment/fcwz0gk/?utm_source=share&utm_medium=web2x&context=3
(use-package pyvenv
  :config
  (pyvenv-mode 1)
  (add-hook 'python-mode-hook
            (lambda ()
              (envrc-reload)
              (let ((venv-path (or (getenv "VIRTUAL_ENV")
                                   (locate-dominating-file default-directory ".venv"))))
                (when venv-path
                  (pyvenv-activate venv-path))))))

;; Use python-shell-interpreter to respect the virtual environment
(setq python-shell-interpreter "python3")

;; Update lsp-pyright configuration dynamically based on direnv's VIRTUAL_ENV
(add-hook 'python-mode-hook
          (lambda ()
            (envrc-reload)
            (let ((venv-path (getenv "VIRTUAL_ENV")))
              (when venv-path
                (setq lsp-pyright-venv-path venv-path
                      lsp-pyright-python-executable-cmd (concat venv-path "/bin/python"))))))


;; LSP -------------------------------------------------------------------------

(use-package! lsp-mode
  ;; :general
  ;; ('
  ;;  "a" 'org-mru-clock-add-note
  ;;  "h" 'org-mru-clock-to-history
  ;;  "i" 'org-mru-clock-in
  ;;  "n" 'org-mru-clock-show-narrowed
  ;;  "g" 'org-mru-clock-goto
  ;;  "s" 'org-mru-clock-select-recent-task)
  :config
  ;; Code lenses (the "N calls" / "N references" overlays above definitions)
  ;; clutter the buffer; the same info is a `lsp-find-references' away
  (setq lsp-lens-enable nil)
  ;; Add the `env' directory to the list of directories to ignore for the LSP
  ;; client under the assumption/convention that this is where virtual
  ;; environments will be stored in my Python projects
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]venv\\'")
  ;; renv project libraries are large and never need watching
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]renv\\'"))

;; (use-package! lsp-ui
;;   :config
;;   (general-def 'normal "'" lsp-ui-mode-map)
;;   (general-def 'lsp-ui-mode-map
;;     "c" #'dp-lsp-ui-doc-toggle-show-with-cursor
;;     "e" #'flycheck-list-errors
;;     "g" #'lsp-ui-doc-glance
;;     "G" #'lsp-ui-doc-show
;;     "m" #'dp-lsp-ui-doc-toggle-show-with-mouse
;;     "s" #'lsp-ui-sideline-toggle-symbols-info))

(defun dp-lsp-ui-doc-toggle-show-with-cursor ()
  "Toggle the value of `lsp-ui-doc-show-with-cursor'"
  (interactive)
  (if lsp-ui-doc-show-with-cursor
      (setq lsp-ui-doc-show-with-cursor nil)
    (setq lsp-ui-doc-show-with-cursor t)))

(defun dp-lsp-ui-doc-toggle-show-with-mouse ()
  "Toggle the value of `lsp-ui-doc-show-with-mouse'"
  (interactive)
  (if lsp-ui-doc-show-with-mouse
      (setq lsp-ui-doc-show-with-mouse nil)
    (setq lsp-ui-doc-show-with-mouse t)))


;; shell -----------------------------------------------------------------------

;; Turn off automatic company completion in shell mode buffers (note that you
;; can still use `C-SPC' to manually invoke a completion). In sh-mode company
;; tries to find a completion by looking up all of the available shell commands
;; on $PATH which sometimes locks up Emacs for 5 or 10 seconds at a time (and is
;; hardly ever very useful)
(add-hook 'sh-mode-hook (lambda () (setq-local company-idle-delay nil)))


;; chatgpt-shell ---------------------------------------------------------------

;; (setq slack-prompt
;;       "You are ChatGPT, and your responses will be pasted directly into Slack. Slack supports a limited set of Markdown-like formatting. Format your responses accordingly using the following rules:

;; - Use `*bold*` for bold text.
;; - Use `_italic_` for italic text.
;; - Use `` `inline code` `` for inline code.
;; - Use triple backticks for multi-line code blocks **without specifying a language**. Don't include any extra newlines of whitespace after the code.
;; - Use `>` for blockquotes.
;; - Use `-` or `•` for bullet points.
;; - Use newlines to separate paragraphs (avoid excessive whitespace).
;; - Avoid using full Markdown features that Slack does not support (e.g., headings `#`, tables, or full hyperlinks `[text](url)`, as they won’t render properly).
;; - Avoid lists that have embedded multi-line code blocks as they won’t render properly.

;; ;; Ensure that your responses are well-structured, easy to read, and formatted for direct use in Slack.")

;; (use-package! chatgpt-shell
;;   :config
;;   (setq chatgpt-shell-openai-key
;;         (lambda ()
;;           (auth-source-pick-first-password :host "api.openai.com")))
;;   (map! :leader
;;         :desc "ChatGPT Shell" "l" #'chatgpt-shell)
;;   (map! :map chatgpt-shell-mode-map
;;         "M-RET" #'chatgpt-shell-submit
;;         "RET" nil) ; Default is that RET sends a command to the LLM
;;   ;; (push (cons "Slack markdown" slack-prompt) chatgpt-shell-system-prompts)
;;   )

;; (after! chatgpt-shell
;;   (map! :map chatgpt-shell-mode-map
;;         :localleader
;;         :desc "Send message"        "s" #'chatgpt-shell-send-message
;;         :desc "Clear buffer"        "c" #'chatgpt-shell-clear-buffer
;;         :desc "Show history"        "h" #'chatgpt-shell-show-history
;;         :desc "Regenerate response" "r" #'chatgpt-shell-regenerate-response))


;; gptel -----------------------------------------------------------------------

;; ;; NOTE: uses the entry in ~/.authinfo for credentials
;; (use-package! gptel
;;   :config
;;   (map! :leader
;;         :desc "Send LLM query" "k" #'gptel-menu)
;;   (map! :map chatgpt-shell-mode-map
;;         "M-RET" #'gptel-send)
;;   (setq gptel-default-mode #'org-mode))

;; Functions for cleaning up gptel responses in shell modes
(defun dp-gptel-fix-shell-newlines (start end)
  "Remove unwanted newlines before gptel responses in shell modes."
  (when (derived-mode-p 'shell-mode 'eshell-mode 'term-mode 'vterm-mode)
    (save-excursion
      ;; Look backwards from start to find and remove newlines
      (goto-char start)
      (while (and (> (point) (point-min))
                  (looking-back "\n" (1- (point))))
        (delete-char -1)
        (setq start (1- start))
        (setq end (1- end))))))

(defun dp-gptel-shell-mode-setup ()
  "Configure gptel for shell modes without extra newlines."
  (when (derived-mode-p 'shell-mode 'eshell-mode 'term-mode 'vterm-mode)
    ;; Set buffer-local variable to override default "\n\n" separator
    (setq-local gptel-response-separator "")))

(after! gptel

  ;; Add keybindings to `gptel-mode-map'
  (map! :map gptel-mode-map
        "M-<return>" #'gptel-send
        :leader
        "k" #'dp-gptel-clear-history)

  ;; Register the backend and its models. See the `gptel' org-roam documentation
  ;; for an explanation for how these model names were obtained
  (gptel-make-anthropic "Claude"
    :stream t
    :key 'gptel-api-key-from-auth-source
    :models '(claude-opus-4-5-20251101
              claude-sonnet-4-5-20250929
              claude-haiku-4-5-20251001))

  ;; ;; Pick the default model
  ;; ;; For some reason I get a warning when starting with sonnet
  ;; (setq gptel-model 'claude-sonnet-4-20250514)
  (setq gptel-model 'gpt-4o)

  ;; Set org-mode as the default rather than markdown mode
  (setq gptel-default-mode #'org-mode)

  ;; Hook runs after gptel inserts a response, allowing us to clean up unwanted formatting
  (add-hook 'gptel-post-response-functions #'dp-gptel-fix-shell-newlines)

  ;; These hooks ensure gptel configuration is applied when shell buffers are created
  ;; Each shell mode needs its own hook since they're separate major modes
  (add-hook 'shell-mode-hook #'dp-gptel-shell-mode-setup)
  (add-hook 'eshell-mode-hook #'dp-gptel-shell-mode-setup)
  (add-hook 'term-mode-hook #'dp-gptel-shell-mode-setup)
  (add-hook 'vterm-mode-hook #'dp-gptel-shell-mode-setup))

(use-package! gptel-prompts
  :after gptel
  :config
  (setq gptel-prompts-directory "~/.doom.d/gptel-prompt-entries")
  (gptel-prompts-update)
  (gptel-prompts-add-update-watchers)
  ;; Preserve default gptel directives
  (setq gptel-directives
        (append '((default . "You are a large language model living in Emacs and a helpful assistant. Respond concisely.")
                  (programming . "You are a large language model and a careful programmer. Provide code and only code as output without any additional text, prompt or note.")
                  (writing . "You are a large language model and a writing assistant. Respond concisely.")
                  (chat . "You are a large language model and a conversation partner. Respond concisely."))
                gptel-directives)))

(defun dp-gptel-clear-history ()
  "Erase the current `gptel-mode' conversation and re‑initialise the buffer.

After running, the buffer is identical to what you get from
`M-x gptel` (or `C-u M-x gptel`) but it keeps the same buffer
name, major mode and backend/model settings."
  (interactive)
  (unless gptel-mode
    (user-error "This command only works in a gptel chat buffer"))
  (let ((inhibit-read-only t))
    ;; 1. Remove every gptel overlay and its text properties
    (remove-overlays (point-min) (point-max) 'gptel t)
    (set-text-properties (point-min) (point-max) nil)

    ;; 2. Forget the saved bounds so the next save doesn’t resurrect them
    (setq-local gptel--bounds nil)

    ;; 3. Wipe the visible text
    (erase-buffer)

    ;; 4. Insert the standard first‑prompt prefix
    (insert (gptel-prompt-prefix-string))
    (goto-char (point-max)))

  (message "gptel history cleared – start typing a new prompt."))


;; uncollected functions -------------------------------------------------------

(defun whitespace-cleanup-force ()
  "Like `whitespace-cleanup', but always cleans everything.
The `whitespace-cleanup' function only cleans the types of
whitespace that are included in `whitespace-style'. However, this
variable also controls what you see in `whitespace-mode', and
sometimes you don't want to visualize every type of whitespace,
but when you call `whitespace-cleanup-force' you still want to
zap it."
  (interactive)
  (let* ((whitespace-style
          '(tabs
            spaces
            trailing
            lines
            space-before-tab
            newline
            indentation
            empty
            space-after-tab
            space-mark
            tab-mark
            newline-mark)))
    (whitespace-cleanup)))

(load! "lisp/utils/title-case.el")
(general-def "M-T" #'dp-title-case-region-or-line)

(load! "lisp/utils/align-regexp-variants.el")
(general-def '(normal visual)
  "+" #'align-regexp-=)

(load! "lisp/occur-non-ascii/occur-non-ascii.el")

(defun fill-by-sentence ()
  "Fills the current paragraph, but starts each sentence on a new line."
  (interactive)
  (save-excursion
    ;; Select the entire paragraph
    (mark-paragraph)
    ;; Move to the start of the paragraph
    (goto-char (region-beginning))
    ;; Record the location of the end of the paragraph
    (let ((end-of-paragraph (copy-marker (region-end))))
      ;; Loop over each sentence in the paragraph
      (forward-sentence)
      ;;
      (while (and (< (point) end-of-paragraph) (not (equal (following-char) ?\n)))
        ;; Check that we don't have an instance of one of the following known
        ;; false positive sentence endings
        (unless (let* ((prev-line-str (buffer-substring (save-excursion (beginning-of-line) (point))
                                                       (point)))
                      (next-line-str (buffer-substring (point)
                                                       (save-excursion (end-of-line) (point)))))
                  (or (string-match-p "e\\.g\\.$" prev-line-str)
                      (string-match-p "i\\.e\\.$" prev-line-str)
                      (string-match-p "c\\.f\\.$" prev-line-str)
                      (and (string-match-p "etc\\.$" prev-line-str)
                           (string-match-p "[[:blank:]]*[^[:upper:]]" next-line-str))))
          (delete-region (point) (progn (skip-chars-forward " \t") (point)))
          (insert "\n"))
        (forward-sentence))))
  (pop-mark))

;; from https://gist.github.com/kristianhellquist/3082383?permalink_comment_id=2373734#gistcomment-2373734
(defun copy-current-line-position-to-clipboard ()
  "Copy current line in file to clipboard as '</path/to/file>:<line-number>'."
  (interactive)
  (let ((path-with-line-number
         (concat (buffer-file-name) ":" (number-to-string (line-number-at-pos)))))
    (kill-new path-with-line-number)
    (message (concat path-with-line-number " copied to clipboard"))))

;;; ---------------------------------------------------------------------------
;;; [P0095 SQL+Jinja highlighting]  -- ETL table scripts
;;; ---------------------------------------------------------------------------
;; PAIRED WITH the `(package! jinja2-mode)' entry in ~/.doom.d/packages.el
;; (same "P0095 SQL+Jinja" tag). To remove this feature, delete BOTH the
;; packages.el line AND this block, then `doom sync' + restart. grep the tag
;; across ~/.doom.d/ to find every piece.
;;
;; The .sql files under etl/event-table-scripts/ are NOT plain SQL: they carry
;; a Jinja2 overlay -- {{ study_name }}, {% macro ... %}, {# comment #} -- that a
;; dbt-style renderer expands before the SQL is sent to Snowflake. Plain
;; sql-mode does not understand that overlay. The most visible breakage: an
;; apostrophe inside a {# #} comment (e.g. "CTE's", "app's") looks to sql-mode
;; like the opening quote of a string literal, so string-face highlighting
;; bleeds across everything after it until the next stray quote.
;;
;; Fix: a small polymode with sql-mode as the HOST and the Jinja delimiters as
;; INNER regions. Two inner span types, deliberately kept separate:
;;
;;   * {# ... #} comments -> a keyword-free fundamental-mode span that polymode
;;     paints with comment-face via :adjust-face. We do NOT use jinja2-mode for
;;     comments: its comment support is a *multiline font-lock keyword* with
;;     font-lock-multiline never enabled, so multi-line {# #} blocks lose their
;;     face under incremental (jit-lock) refontification -- they revert to plain
;;     text as you scroll the cursor in and out. :adjust-face is reapplied by
;;     polymode on every span refontification, so it is stable (it is the same
;;     mechanism that keeps Rmd code-chunk backgrounds stable).
;;
;;   * {{ ... }} / {% ... %} code -> real jinja2-mode (prog-mode if that package
;;     is ever missing -- no Jinja colours then, but still not SQL).
;;
;; HOSTMODE :protect-font-lock t is load-bearing. Without it poly-lock fontifies
;; the WHOLE buffer with the host (sql-mode) first and then re-fontifies each
;; inner span on top. That host sweep colours the comment prose as SQL (keywords
;; like "union"/"and"/"count", numbers, quoted strings), and the fundamental-mode
;; comment span has no keywords to clear them, so :adjust-face (which *appends*
;; at low priority) only fills the gaps -- leaving SQL faces showing through the
;; grey. protect-font-lock t skips the host sweep, so each span is fontified only
;; by its own mode; sql-mode is narrowed to the SQL spans and never touches the
;; comments (which also makes the original apostrophe string-bleed impossible).
;;
;; Activation is lazy, via auto-mode-alist: the polymode is defined the first
;; time such a file is opened, so Doom startup stays cheap and polymode is not
;; required until needed. The path regexp matches the DIRECTORY by name, so it
;; applies across every P0095 git worktree, not just one checkout.
;;
;; Implementation note: the polymode is built by `eval'ing a quoted form at
;; runtime (after polymode is required) instead of calling the define-* macros
;; directly. This keeps those macros out of the byte-compile path, so config.el
;; cannot fail to compile with "void-function define-hostmode" when polymode is
;; not yet loaded.
(defun my/sql-jinja-mode ()
  "Major-mode selector: sql-mode host with a Jinja2 inner overlay (polymode).
Used for the templated ETL table scripts under etl/event-table-scripts/.
See the [P0095 SQL+Jinja highlighting] tag in packages.el for the paired dep."
  (interactive)
  (require 'polymode)
  (unless (fboundp 'poly-sql-jinja-mode)
    (let ((code (if (fboundp 'jinja2-mode) 'jinja2-mode 'prog-mode)))
      (eval
       `(progn
          ;; protect-font-lock t => no whole-buffer host sweep; see block header.
          (define-hostmode poly-sql-jinja-hostmode
            :mode 'sql-mode
            :protect-font-lock t)
          ;; {# ... #}: painted with comment-face by polymode itself (stable on
          ;; scroll), delimiters with comment-delimiter-face.
          (define-innermode poly-sql-jinja-comment-innermode
            :mode 'fundamental-mode
            :head-matcher "{#"
            :tail-matcher "#}"
            :head-mode 'body
            :tail-mode 'body
            :adjust-face 'font-lock-comment-face
            :head-adjust-face 'font-lock-comment-delimiter-face
            :tail-adjust-face 'font-lock-comment-delimiter-face)
          ;; {{ ... }} and {% ... %}: real Jinja highlighting. The base pattern
          ;; is '?{[{%] / [}%]}'? -- the char classes exclude '#' so it never
          ;; swallows a {# #} comment span, and the optional leading/trailing '
          ;; absorbs a quote glued to the braces, as in the quote-splice idiom
          ;; '{{ "', '".join(xs) }}'. Without that ' the quote is chopped into a
          ;; host SQL span where it can't pair with its partner (which lives on
          ;; the far side of the {{ }}), so sql-mode opens an unterminated
          ;; string and bleeds string-face over everything up to the next {{.
          ;;
          ;; The head-matcher is a function rather than the bare regexp so it
          ;; can SKIP any {{/{% that sits after a -- on the same line, i.e.
          ;; inside a SQL line comment. Polymode builds a flat span partition,
          ;; so a {{ }} inside a comment would otherwise carve the comment into
          ;; three spans -- and the host SQL tail after }} would lose its
          ;; comment face (keywords like "for" would light up) since the -- is
          ;; stranded in the preceding span. By declining to match there, the
          ;; whole comment line stays a single host span that sql-mode greys as
          ;; one comment. Trade-off: {{ }} inside a comment gets no Jinja
          ;; colors, which is fine -- it reads as comment prose. The tail needs
          ;; no such guard: if the head is outside a comment, so is its }}.
          (define-innermode poly-sql-jinja-code-innermode
            :mode ',code
            :head-matcher
            (lambda (ahead)
              (let ((search (if (< ahead 0) #'re-search-backward #'re-search-forward))
                    result)
                (while (and (not result) (funcall search "'?{[{%]" nil t))
                  (let ((mb (match-beginning 0)) (me (match-end 0)))
                    (unless (save-excursion
                              (save-match-data
                                (goto-char mb)
                                (re-search-backward "--" (line-beginning-position) t)))
                      (setq result (cons mb me)))))
                result))
            :tail-matcher "[}%]}'?"
            :head-mode 'body
            :tail-mode 'body)
          (define-polymode poly-sql-jinja-mode
            :hostmode 'poly-sql-jinja-hostmode
            :innermodes '(poly-sql-jinja-comment-innermode
                          poly-sql-jinja-code-innermode)))
       t)))
  (poly-sql-jinja-mode))

(add-to-list 'auto-mode-alist
             '("/event-table-scripts/[^/]*\\.sql\\'" . my/sql-jinja-mode))
;;; ---------------------------------------------------------------------------
;;; end [P0095 SQL+Jinja highlighting]
;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; Markdown preview via grip (:lang (markdown +grip))
;;; ---------------------------------------------------------------------------
;; Toggle with `SPC m p'. Uses the go-grip backend (>= 0.9): renders locally
;; (no GitHub API, no rate limits) with GitHub styling and mermaid support.
;; Dark mode follows the OS appearance (prefers-color-scheme); `grip-theme'
;; is ignored — go-grip 0.9 removed --theme, so ~/.local/bin/go-grip is a
;; wrapper that strips that flag before exec'ing ~/go/bin/go-grip.
(after! grip-mode
  (setq grip-command 'go-grip
        ;; Credentials from ~/.authinfo, only used if falling back to the
        ;; Python `grip' backend (which renders via GitHub's API).
        grip-github-user "dapritchard"
        grip-github-password
        (auth-source-pick-first-password :host "api.github.com"
                                         :user "dapritchard"))

  ;; `grip-start-process' opens the browser immediately after `start-process',
  ;; racing the server's port bind — the first page load can hit "can't
  ;; connect". Poll the port (up to ~5s) before handing the URL to the
  ;; browser.
  (defadvice! +grip--wait-for-server-a (fn url)
    :around #'grip--browse-url
    (cl-loop repeat 50
             until (ignore-errors
                     (delete-process
                      (open-network-stream "grip-probe" nil
                                           grip-preview-host grip--port))
                     t)
             do (sleep-for 0.1))
    (funcall fn url)))

;;; ---------------------------------------------------------------------------
;;; espanso text expansions
;;; ---------------------------------------------------------------------------
(defvar dp-espanso-match-file
  (expand-file-name "~/Library/Application Support/espanso/match/base.yml")
  "The espanso match file holding the user's text expansions.")

(defun dp-espanso-edit-matches ()
  "Visit the espanso match file, ready to add a static expansion.
Point is left at the end of the first block of entries under `matches:',
which holds the plain trigger/replace pairs.  New expansions are nearly
always of that kind, so this is a more useful landing spot than the end of
the file, where the dynamic (date, shell) matches live.  Editing the file
directly is preferable to a prompt-driven command since the existing
triggers stay in view and multi-line or quoted replacements need no special
handling; espanso reloads the file on save."
  (interactive)
  (find-file dp-espanso-match-file)
  (goto-char (point-min))
  (if (and (re-search-forward "^matches:" nil t)
           (re-search-forward "^[ \t]*$" nil t))
      (end-of-line 0)
    (goto-char (point-max))))

(map! :leader
      (:prefix "o"
       :desc "Espanso matches" "e" #'dp-espanso-edit-matches))
