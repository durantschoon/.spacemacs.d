;; -*- mode: emacs-lisp; lexical-binding: t -*-
;; This file is loaded by Spacemacs at startup.
;; It must be stored in your home directory.

(defcustom bds/light-theme 'modus-operandi-deuteranopia
  "The theme to use when the background is set to light."
  :type 'symbol
  :group 'bds)

(defcustom bds/dark-theme 'modus-vivendi-deuteranopia
  "The theme to use when the background is set to dark."
  :type 'symbol
  :group 'bds)

(defcustom bds/compact-font-hosts '("geeeks")
  "Hostnames that prefer a smaller default font height (120 instead of 130)."
  :type '(repeat string)
  :group 'bds)

(defun dotspacemacs/layers ()
  "Layer configuration:
This function should only modify configuration layer settings."
  (setq-default
   ;; Base distribution to use. This is a layer contained in the directory
   ;; `+distribution'. For now available distributions are `spacemacs-base'
   ;; or `spacemacs'. (default 'spacemacs)
   dotspacemacs-distribution 'spacemacs

   ;; Lazy installation of layers (i.e. layers are installed only when a file
   ;; with a supported type is opened). Possible values are `all', `unused'
   ;; and `nil'. `unused' will lazy install only unused layers (i.e. layers
   ;; not listed in variable `dotspacemacs-configuration-layers'), `all' will
   ;; lazy install any layer that support lazy installation even the layers
   ;; listed in `dotspacemacs-configuration-layers'. `nil' disable the lazy
   ;; installation feature and you have to explicitly list a layer in the
   ;; variable `dotspacemacs-configuration-layers' to install it.
   ;; (default 'unused)
   dotspacemacs-enable-lazy-installation 'unused

   ;; If non-nil then Spacemacs will ask for confirmation before installing
   ;; a layer lazily. (default t)
   dotspacemacs-ask-for-lazy-installation t

   ;; List of additional paths where to look for configuration layers.
   ;; Paths must have a trailing slash (i.e. "~/.mycontribs/")
   dotspacemacs-configuration-layer-path '()

   ;; List of configuration layers to load.
   dotspacemacs-configuration-layers
   '(
     ;; ----------------------------------------------------------------
     ;; Example of useful layers you may want to use right away.
     ;; Uncomment some layer names and press `SPC f e R' (Vim style) or
     ;; `M-m f e R' (Emacs style) to install them.
     ;; ----------------------------------------------------------------
     (auto-completion :variables
                      auto-completion-enable-help-tooltip t
                      auto-completion-enable-snippets-in-popup t
                      auto-completion-private-snippets-directory "~/.spacemacs.d/snippets"
                      auto-completion-enable-sort-by-usage t)
     better-defaults
     (c-c++ :variables
            c-c++-backend 'lsp-clangd
            c-c++-lsp-enable-semantic-highlight t
            c-c++-enable-clang-format-on-save t)
     ;; need to install clojure for your system, also brew install clojure-lsp on darwin
     (clojure :variables
              clojure-enable-sayid t
              clojure-enable-clj-refactor t
              clojure-enable-linters 'clj-kondo
              cider-prompt-for-symbol nil)
     (colors :variables
             colors-enable-nyan-cat-progress-bar t)
     command-log
     csv
     dap
     ;; docker installs
     ;; for lsp
     ;; npm i -g dockerfile-language-server-nodejs
     ;; linting on osx
     ;; brew install hadolint
     (docker :variables
             docker-dockerfile-backend 'lsp)
     emacs-lisp
     emoji
     git
     go
     graphql
     ;; gtags ;; see layer for set up first, modify install emacs script
     haskell
     (helm :variables
           spacemacs-helm-rg-max-column-number 1024
           helm-follow-mode t)
     helpful
     html
     (javascript :variables
                 js2-mode-show-strict-warnings nil
                 javascript-import-tool 'import-js
                 javascript-fmt-tool 'prettier
                 javascript-fmt-on-save t
                 ;; node-add-modules-path t ; instead of adding node binaries to exec-path
                 javascript-backend 'lsp)
     (llm-client :variables
                 ;; Note I have my api-key set in my ~/.authinfo.gpg (on mac)
                 ;; in this format:
                 ;; machine api.openai.com login apikey password TOKEN
                 ;; but I'm starting testing with local ollama, not openai api
                 llm-client-enable-gptel t
                 llm-client-enable-ellama t)
     (lsp ;; only available in develop branch of spacemacs
      :variables lsp-lens-enable t)
     (major-modes :variables
                  c-multiline-string-start-char "/*"
                  arduino-executable "arduino-cli"
                  arduino-cli-verify t
                  arduino-cli-warnings 'all)
     markdown
     ;; mermaid
     multiple-cursors
     (org :variables
          org-hide-emphasis-markers t ;; like on /italics/ and *bold*
          org-enable-modern-support nil ;; has a bad unicode for ***
          org-startup-indented t
          org-enable-valign t
          org-agenda-block-separator 8411 ;; fancy dots at top
          )
     osx ;; hopefully this only activates on osx
     ;; python packages installed into "default" virtual environment
     ;; NEW see https://gist.github.com/durantschoon/f20657f038400859329303dded831c86
     (python :variables
             python-formatter 'black
             tab-width 2
             python-indent-offset 2
             python-format-on-save t
             python-backend 'lsp ;; new trying this
             python-sort-imports-on-save t)
     ;; react
     (rust :variables
           rust-backend 'lsp
           lsp-rust-analyzer-cargo-auto-reload t
           rustic-format-on-save t)
     scheme
     search-engine
     ;; user `M-m '` like vscode to open/hide a shell
     (shell :variables
            shell-default-height 30
            shell-default-position 'bottom)
     sml ;; Standard ML ... why do I need this again?
     spell-checking
     sql
     syntax-checking
     terraform
     (tern :variables
           tern-command '("node" ""))
     (treemacs :variables
               treemacs-use-git-mode 'deferred
               treemacs-lock-width t)
     typescript
     (unicode-fonts :variables
                    unicode-fonts-force-multi-color-on-mac t
                    unicode-fonts-enable-ligatures t
                    unicode-fonts-ligature-modes '(prog-mode org-mode))
     version-control
     yaml)
   ;; List of additional packages that will be installed without being wrapped
   ;; in a layer (generally the packages are installed only and should still be
   ;; loaded using load/require/use-package in the user-config section below in
   ;; this file). If you need some configuration for these packages, then
   ;; consider creating a layer. You can also put the configuration in
   ;; `dotspacemacs/user-config'. To use a local version of a package, use the
   ;; `:location' property: '(your-package :location "~/path/to/your-package/")
   ;; Also include the dependencies as they will not be resolved automatically.
   dotspacemacs-additional-packages '(auto-minor-mode
                                      avy
                                      buffer-move
                                      ;; Vendored clone, not a recipe:
                                      ;; installing this from our own config
                                      ;; dies with an infinite eager
                                      ;; macro-expansion
                                      ;; (excessive-lisp-nesting) triggered by
                                      ;; something in this file -- the package
                                      ;; itself installs cleanly under emacs -Q.
                                      ;; Kept out of elpa because Spacemacs
                                      ;; prunes anything there it did not
                                      ;; install. clean-install.sh clones it
                                      ;; into local/ on a new machine.
                                      ;;
                                      ;; The location must be a STRING path,
                                      ;; not the symbol `local': for packages
                                      ;; owned by the dotfile (not a layer),
                                      ;; `configuration-layer/get-location-directory'
                                      ;; resolves `local' to
                                      ;; ~/.emacs.d/private/local/<pkg>/, so a
                                      ;; clone in ~/.spacemacs.d/local/ never
                                      ;; reaches `load-path' and use-package
                                      ;; silently no-ops. A string path is
                                      ;; added to `load-path' verbatim.
                                      (claude-code-ide
                                       :location "~/.spacemacs.d/local/claude-code-ide/")
                                      ;; deps for claude-code-ide, which does
                                      ;; not resolve them from local/
                                      websocket
                                      transient
                                      web-server
                                      ;; GitHub Copilot (from MELPA, with Next Edit Suggestions / NES support)
                                      copilot
                                      editorconfig
                                      (emacs-cody :location local)
                                      exec-path-from-shell
                                      expand-region
                                      helm-rg
                                      jsonnet-mode
                                      jsonrpc
                                      key-chord
                                      keychain-environment
                                      markdown-toc
                                      multiple-cursors
                                      org-tidy
                                      prettier-js
                                      rg
                                      spinner
                                      visual-regexp-steroids
                                      pcre2el)
   ;; A list of packages that cannot be updated.
   dotspacemacs-frozen-packages '()

   ;; A list of packages that will not be installed and loaded.
   dotspacemacs-excluded-packages '()

   ;; Defines the behaviour of Spacemacs when installing packages.
   ;; Possible values are `used-only', `used-but-keep-unused' and `all'.
   ;; `used-only' installs only explicitly used packages and deletes any unused
   ;; packages as well as their unused dependencies. `used-but-keep-unused'
   ;; installs only the used packages but won't delete unused ones. `all'
   ;; installs *all* packages supported by Spacemacs and never uninstalls them.
   ;; (default is `used-only')
   dotspacemacs-install-packages 'used-only))

(defun dotspacemacs/init ()
  "Initialization:
This function is called at the very beginning of Spacemacs startup,
before layer configuration.
It should only modify the values of Spacemacs settings."

  ;; Suppress the deprecation warnings older packages raise through
  ;; `display-warning'. Note this does NOT cover byte-compiler warnings --
  ;; those go through `byte-compile-warn' and ignore these variables
  ;; entirely, which is why suppressing harder here never silenced the
  ;; "is an obsolete macro" noise. See `package-quickstart' below for that.
  ;;
  ;; `warning-minimum-level' is deliberately NOT set to :emergency here.
  ;; It used to be, in three separate places, and it hid genuine errors --
  ;; a config that fails loudly is the whole point of the Testing Zone.
  (setq warning-suppress-types
        '((files missing-lexbind-cookie)
          (files)
          (defadvice)
          (obsolete)
          (deprecated)
          (callf)
          (destructuring-bind)
          (define-minor-mode)
          (case)
          (invalid-face)
          (native-compiler)))
  (setq warning-suppress-log-types
        '((files missing-lexbind-cookie)
          (files)
          (defadvice)
          (obsolete)
          (deprecated)
          (callf)
          (destructuring-bind)
          (define-minor-mode)
          (case)
          (invalid-face)
          (native-compiler)))
  ;; Exclude the obsolete category rather than allow-listing one category:
  ;; `(cl-functions)' is a positive list, so it silently dropped every other
  ;; warning too, including ones worth reading.
  (setq byte-compile-warnings '(not obsolete))

  ;; If "'spacemacs|dotspacemacs-backward-compatibility' is an obsolete
  ;; macro" ever returns, it is an ELPA staleness problem, not a config one,
  ;; and no amount of suppression here will touch it -- it fires while
  ;; init.el is still loading. hybrid-mode is built by quelpa from
  ;; layers/+distributions/spacemacs-bootstrap/local/hybrid-mode/ in the
  ;; Spacemacs tree. That source dropped the macro, but an incrementally
  ;; updated checkout keeps serving the old build. Fix by forcing a rebuild:
  ;;   rm -rf ~/.emacs.d/elpa/*/develop/hybrid-mode-* \
  ;;          ~/.emacs.d/.cache/quelpa/build/hybrid-mode
  ;; then restart. clean-install.sh already covers this by wiping elpa.

  ;; Auto-compile packages without asking
  ;;
  ;; `package-quickstart' is nil (2026-07-19). It was t here while
  ;; `dotspacemacs-enable-package-quickstart' was nil below -- the two
  ;; contradicted, and the raw variable won, so a ~1.2MB generated
  ;; package-quickstart.el was rebuilt and byte-compiled on every start.
  ;; Compiling it is the sole source of the "'spacemacs|dotspacemacs-
  ;; backward-compatibility' is an obsolete macro" warnings that used to
  ;; flood *Messages*: the macro is one Spacemacs deprecated itself, and
  ;; the generated file splices in every package's autoload forms, so the
  ;; warning repeats for each. Turning the feature off removes the file,
  ;; the compile, and the warnings. Costs a little startup time -- that
  ;; speedup was the only thing quickstart bought.
  (setq package-quickstart nil)
  (setq package-native-compile t)
  (setq native-comp-async-report-warnings-errors 'silent)



  ;; This setq-default sexp is an exhaustive list of all the supported
  ;; spacemacs settings.
  (setq-default
   ;; Maximum allowed time in seconds to contact an ELPA repository.
   ;; (default 5)
   dotspacemacs-elpa-timeout 5

   ;; Set `gc-cons-threshold' and `gc-cons-percentage' when startup finishes.
   ;; This is an advanced option and should not be changed unless you suspect
   ;; performance issues due to garbage collection operations.
   ;; (default '(100000000 0.1))
   dotspacemacs-gc-cons '(100000000 0.1)

   ;; Set `read-process-output-max' when startup finishes.
   ;; This defines how much data is read from a foreign process.
   ;; Setting this >= 1 MB should increase performance for lsp servers
   ;; in emacs 27.
   ;; (default (* 1024 1024))
   dotspacemacs-read-process-output-max (* 1024 1024)

   ;; If non-nil then Spacelpa repository is the primary source to install
   ;; a locked version of packages. If nil then Spacemacs will install the
   ;; latest version of packages from MELPA. Spacelpa is currently in
   ;; experimental state please use only for testing purposes.
   ;; (default nil)
   dotspacemacs-use-spacelpa nil

   ;; If non-nil then verify the signature for downloaded Spacelpa archives.
   ;; (default t)
   dotspacemacs-verify-spacelpa-archives t

   ;; If non-nil then spacemacs will check for updates at startup
   ;; when the current branch is not `develop'. Note that checking for
   ;; new versions works via git commands, thus it calls GitHub services
   ;; whenever you start Emacs. (default nil)
   dotspacemacs-check-for-update nil

   ;; If non-nil, a form that evaluates to a package directory. For example, to
   ;; use different package directories for different Emacs versions, set this
   ;; to `emacs-version'. (default 'emacs-version)
   dotspacemacs-elpa-subdirectory 'emacs-version

   ;; One of `vim', `emacs' or `hybrid'.
   ;; `hybrid' is like `vim' except that `insert state' is replaced by the
   ;; `hybrid state' with `emacs' key bindings. The value can also be a list
   ;; with `:variables' keyword (similar to layers). Check the editing styles
   ;; section of the documentation for details on available variables.
   ;; (default 'vim)
   dotspacemacs-editing-style 'emacs
   ;; Name of the Spacemacs dump file. This is the file will be created by the
   ;; portable dumper in the cache directory under dumps sub-directory.
   ;; To load it when starting Emacs add the parameter `--dump-file'
   ;; when invoking Emacs 27 executable on the command line, for instance:
   ;;   ./emacs --dump-file=~/.emacs.d/.cache/dumps/spacemacs.pdmp
   ;; (default spacemacs.pdmp)
   dotspacemacs-emacs-dumper-dump-file "spacemacs.pdmp"
   ;; Name of executable file pointing to emacs 27+. This executable must be
   ;; in your PATH.
   ;; (default "emacs")
   dotspacemacs-emacs-pdumper-executable-file "emacs"
   ;; If non-nil then enable support for the portable dumper. You'll need
   ;; to compile Emacs 27 from source following the instructions in file
   ;; EXPERIMENTAL.org at to root of the git repository.
   ;; (default nil)
   dotspacemacs-enable-emacs-pdumper t
   ;; If non nil output loading progress in `*Messages*' buffer. (default nil)
   dotspacemacs-verbose-loading nil

   ;; If non-nil show the version string in the Spacemacs buffer. It will
   ;; appear as (spacemacs version)@(emacs version)
   ;; (default t)
   dotspacemacs-startup-buffer-show-version t

   ;; Specify the startup banner. Default value is `official', it displays
   ;; the official spacemacs logo. An integer value is the index of text
   ;; banner, `random' chooses a random text banner in `core/banners'
   ;; directory. A string value must be a path to an image format supported
   ;; by your Emacs build.
   ;; If the value is nil then no banner is displayed. (default 'official)
   ;; dotspacemacs-startup-banner (let ((favorite "~/.spacemacs.d/core/banners/img/EmacsIcon.png"))
   ;;                               (if (file-exists-p favorite)
   ;;                                   favorite
   ;;                                 'official))
   dotspacemacs-startup-banner 'official

   ;; Scale factor controls the scaling (size) of the startup banner. Default
   ;; value is `auto' for scaling the logo automatically to fit all buffer
   ;; contents, to a maximum of the full image height and a minimum of 3 line
   ;; heights. If set to a number (int or float) it is used as a constant
   ;; scaling factor for the default logo size.
   dotspacemacs-startup-banner-scale 0.2

   ;; List of items to show in startup buffer or an association list of
   ;; the form `(list-type . list-size)`. If nil then it is disabled.
   ;; Possible values for list-type are:
   ;; `recents' `recents-by-project' `bookmarks' `projects' `agenda' `todos'.
   ;; List sizes may be nil, in which case
   ;; `spacemacs-buffer-startup-lists-length' takes effect.
   ;; The exceptional case is `recents-by-project', where list-type must be a
   ;; pair of numbers, e.g. `(recents-by-project . (7 .  5))', where the first
   ;; number is the project limit and the second the limit on the recent files
   ;; within a project.
   dotspacemacs-startup-lists '((recents . 5)
                                (projects . 7)
                                (bookmarks . 3)
                                (agenda . 7)
                                (todos . 5))

   ;; True if the home buffer should respond to resize events. (default t)
   dotspacemacs-startup-buffer-responsive t

   ;; Show numbers before the startup list lines. (default t)
   dotspacemacs-show-startup-list-numbers t

   ;; The minimum delay in seconds between number key presses. (default 0.4)
   dotspacemacs-startup-buffer-multi-digit-delay 0.4

   ;; If non-nil, show file icons for entries and headings on Spacemacs home buffer.
   ;; This has no effect in terminal or if "nerd-icons" package or the font
   ;; is not installed. (default nil)
   dotspacemacs-startup-buffer-show-icons t

   ;; Default major mode for a new empty buffer. Possible values are mode
   ;; names such as `text-mode'; and `nil' to use Fundamental mode.
   ;; (default `text-mode')
   dotspacemacs-new-empty-buffer-major-mode 'text-mode

   ;; Default major mode of the scratch buffer (default `text-mode')
   dotspacemacs-scratch-mode 'text-mode

   ;; If non-nil, *scratch* buffer will be persistent. Things you write down in
   ;; *scratch* buffer will be saved and restored automatically.
   dotspacemacs-scratch-buffer-persistent nil

   ;; If non-nil, `kill-buffer' on *scratch* buffer
   ;; will bury it instead of killing.
   dotspacemacs-scratch-buffer-unkillable nil

   ;; Initial message in the scratch buffer, such as "Welcome to Spacemacs!"
   ;; (default nil)
   dotspacemacs-initial-scratch-message nil

   ;; List of themes, the first of the list is loaded when spacemacs starts.
   ;; Press `SPC T n' to cycle to the next theme in the list (works great
   ;; with 2 themes variants, one dark and one light)
   ;; dotspacemacs-themes '(spacemacs-dark spacemacs-light)
   dotspacemacs-themes (list bds/dark-theme bds/light-theme)

   ;; Set the theme for the Spaceline. Supported themes are `spacemacs',
   ;; `all-the-icons', `custom', `doom', `vim-powerline' and `vanilla'. The
   ;; first three are spaceline themes. `doom' is the doom-emacs mode-line.
   ;; `vanilla' is default Emacs mode-line. `custom' is a user defined themes,
   ;; refer to the DOCUMENTATION.org for more info on how to create your own
   ;; spaceline theme. Value can be a symbol or list with additional properties.
   ;; (default '(spacemacs :separator wave :separator-scale 1.5))
   ;; Note 'all-the-icons requires fonts to be installed, use
   ;; M-x all-the-icons-install-fonts
   dotspacemacs-mode-line-theme 'all-the-icons

   ;; If non-nil the cursor color matches the state color in GUI Emacs.
   ;; (default t)
   dotspacemacs-colorize-cursor-according-to-state t

   ;; Default font or prioritized list of fonts. This setting has no effect when
   ;; running Emacs in terminal. The font set here will be used for default and
   ;; fixed-pitch faces. The `:size' can be specified as
   ;; a non-negative integer (pixel size), or a floating-point (point size).
   ;; Point size is recommended, because it's device independent. (default 10.0)
   dotspacemacs-default-font
   `("Cascadia Code NF"
     :height ,(let ((host (system-name))
                    (short-host (car (split-string (system-name) "\\."))))
                (if (or (member host bds/compact-font-hosts)
                        (member short-host bds/compact-font-hosts))
                    120
                  130))
     :weight normal
     :width normal
     :powerline-scale 1.1)

   ;; Default icons font, it can be `all-the-icons' or `nerd-icons'.
   dotspacemacs-default-icons-font 'all-the-icons

   ;; The leader key (default "SPC")
   dotspacemacs-leader-key "SPC"

   ;; The key used for Emacs commands `M-x' (after pressing on the leader key).
   ;; (default "SPC")
   dotspacemacs-emacs-command-key "SPC"

   ;; The key used for Vim Ex commands (default ":")
   dotspacemacs-ex-command-key ":"

   ;; The leader key accessible in `emacs state' and `insert state'
   ;; (default "M-m")
   dotspacemacs-emacs-leader-key "M-m"

   ;; Major mode leader key is a shortcut key which is the equivalent of
   ;; pressing `<leader> m`. Set it to `nil` to disable it. (default ",")
   dotspacemacs-major-mode-leader-key ","

   ;; Major mode leader key accessible in `emacs state' and `insert state'.
   ;; (default "C-M-m" for terminal mode, "M-<return>" for GUI mode).
   ;; Thus M-RET should work as leader key in both GUI and terminal modes.
   ;; C-M-m also should work in terminal mode, but not in GUI mode.
   dotspacemacs-major-mode-emacs-leader-key (if window-system "M-<return>" "C-M-m")

   ;; These variables control whether separate commands are bound in the GUI to
   ;; the key pairs `C-i', `TAB' and `C-m', `RET'.
   ;; Setting it to a non-nil value, allows for separate commands under `C-i'
   ;; and TAB or `C-m' and `RET'.
   ;; In the terminal, these pairs are generally indistinguishable, so this only
   ;; works in the GUI. (default nil)
   dotspacemacs-distinguish-gui-tab nil

   ;; Name of the default layout (default "Default")
   dotspacemacs-default-layout-name "Default"

   ;; If non-nil the default layout name is displayed in the mode-line.
   ;; (default nil)
   dotspacemacs-display-default-layout nil

   ;; If non-nil then the last auto saved layouts are resumed automatically upon
   ;; start. (default nil)
   dotspacemacs-auto-resume-layouts nil

   ;; If non-nil, auto-generate layout name when creating new layouts. Only has
   ;; effect when using the "jump to layout by number" commands. (default nil)
   dotspacemacs-auto-generate-layout-names nil

   ;; Size (in MB) above which spacemacs will prompt to open the large file
   ;; literally to avoid performance issues. Opening a file literally means that
   ;; no major mode or minor modes are active. (default is 1)
   dotspacemacs-large-file-size 1

   ;; Location where to auto-save files. Possible values are `original' to
   ;; auto-save the file in-place, `cache' to auto-save the file to another
   ;; file stored in the cache directory and `nil' to disable auto-saving.
   ;; (default 'cache)
   dotspacemacs-auto-save-file-location 'cache

   ;; Maximum number of rollback slots to keep in the cache. (default 5)
   dotspacemacs-max-rollback-slots 5

   ;; If non-nil, the paste transient-state is enabled. While enabled, after you
   ;; paste something, pressing `C-j' and `C-k' several times cycles through the
   ;; elements in the `kill-ring'. (default nil)
   dotspacemacs-enable-paste-transient-state nil

   ;; Which-key delay in seconds. The which-key buffer is the popup listing
   ;; the commands bound to the current keystroke sequence. (default 0.4)
   dotspacemacs-which-key-delay 0.4

   ;; Which-key frame position. Possible values are `right', `bottom' and
   ;; `right-then-bottom'. right-then-bottom tries to display the frame to the
   ;; right; if there is insufficient space it displays it at the bottom.
   ;; It is also possible to use a posframe with the following cons cell
   ;; `(posframe . position)' where position can be one of `center',
   ;; `top-center', `bottom-center', `top-left-corner', `top-right-corner',
   ;; `top-right-corner', `bottom-left-corner' or `bottom-right-corner'
   ;; (default 'bottom)
   dotspacemacs-which-key-position 'right-then-bottom

   ;; Control where `switch-to-buffer' displays the buffer. If nil,
   ;; `switch-to-buffer' displays the buffer in the current window even if
   ;; another same-purpose window is available. If non-nil, `switch-to-buffer'
   ;; displays the buffer in a same-purpose window even if the buffer can be
   ;; displayed in the current window. (default nil)
   dotspacemacs-switch-to-buffer-prefers-purpose nil

   ;; Make consecutive tab key presses after commands such as
   ;; `spacemacs/alternate-buffer' (SPC TAB) cycle through previous
   ;; buffers/windows/etc. Please see the option's docstring for more information.
   ;; Set the option to t in order to enable cycling for all current and
   ;; future cycling commands. Alternatively, choose a subset of the currently
   ;; supported commands: '(alternate-buffer alternate-window). (default nil)
   dotspacemacs-enable-cycling nil

   ;; Whether side windows (such as those created by treemacs or neotree)
   ;; are kept or minimized by `spacemacs/toggle-maximize-window' (SPC w m).
   ;; (default t)
   dotspacemacs-maximize-window-keep-side-windows t

   ;; If nil, no load-hints enabled. If t, enable the `load-hints' which will
   ;; put the most likely path on the top of `load-path' to reduce walking
   ;; through the whole `load-path'. It's an experimental feature to speedup
   ;; Spacemacs on Windows. Refer the FAQ.org "load-hints" session for details.
   ;;
   ;; DISABLED (2026-07-19): this feature installs an *interpreted*
   ;; :filter-args advice on `require' (require@LOAD-HINTS in
   ;; core-spacemacs.el). Interpreted closures are macroexpanded at call
   ;; time, so when macro expansion itself calls `require' -- as
   ;; obsolete/cl.el's `lexical-let' does via `cl--function-convert' --
   ;; the advice body is expanded under the still-active expansion
   ;; environment and recurses forever:
   ;;   "Eager macro-expansion failure: (excessive-lisp-nesting 1601)".
   ;; Trigger in practice: ANY package install. Autoload generation opens
   ;; package .el files in `emacs-lisp-mode', our hook loads eval-sexp-fu
   ;; (which uses `lexical-let'), and the install dies, leaving the
   ;; package half-installed (no autoloads file -- websocket and
   ;; web-server were both found in that state). This is also what broke
   ;; the original claude-code-ide recipe install; `emacs -Q' worked
   ;; because the advice does not exist there.
   ;; See also the (defvar load-hints) in `dotspacemacs/user-init'.
   dotspacemacs-enable-load-hints nil

   ;; If t, enable the `package-quickstart' feature to avoid full package
   ;; loading, otherwise no `package-quickstart' attemption (default nil).
   ;; Refer the FAQ.org "package-quickstart" section for details.
   dotspacemacs-enable-package-quickstart nil

   ;; If non-nil a progress bar is displayed when spacemacs is loading. This
   ;; may increase the boot time on some systems and emacs builds, set it to
   ;; nil to boost the loading time. (default t)
   dotspacemacs-loading-progress-bar t

   ;; If non-nil the frame is fullscreen when Emacs starts up. (default nil)
   ;; (Emacs 24.4+ only)
   dotspacemacs-fullscreen-at-startup t

   ;; If non-nil `spacemacs/toggle-fullscreen' will not use native fullscreen.
   ;; Use to disable fullscreen animations in OSX. (default nil)
   dotspacemacs-fullscreen-use-non-native nil

   ;; If non-nil the frame is maximized when Emacs starts up.
   ;; Takes effect only if `dotspacemacs-fullscreen-at-startup' is nil.
   ;; (default t) (Emacs 24.4+ only)
   dotspacemacs-maximized-at-startup t

   ;; If non-nil the frame is undecorated when Emacs starts up. Combine this
   ;; variable with `dotspacemacs-maximized-at-startup' to obtain fullscreen
   ;; without external boxes. Also disables the internal border. (default nil)
   dotspacemacs-undecorated-at-startup t

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's active or selected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-active-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's inactive or deselected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-inactive-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes the
   ;; transparency level of a frame background when it's active or selected. Transparency
   ;; can be toggled through `toggle-background-transparency'. (default 90)
   dotspacemacs-background-transparency 90

   ;; If non-nil show the titles of transient states. (default t)
   dotspacemacs-show-transient-state-title t

   ;; If non-nil show the color guide hint for transient state keys. (default t)
   dotspacemacs-show-transient-state-color-guide t

   ;; If non-nil unicode symbols are displayed in the mode line.
   ;; If you use Emacs as a daemon and wants unicode characters only in GUI set
   ;; the value to quoted `display-graphic-p'. (default t)
   dotspacemacs-mode-line-unicode-symbols t

   ;; If non-nil smooth scrolling (native-scrolling) is enabled. Smooth
   ;; scrolling overrides the default behavior of Emacs which recenters point
   ;; when it reaches the top or bottom of the screen. (default t)
   dotspacemacs-smooth-scrolling t

   ;; Show the scroll bar while scrolling. The auto hide time can be configured
   ;; by setting this variable to a number. (default t)
   dotspacemacs-scroll-bar-while-scrolling t

   ;; Control line numbers activation.
   ;; If set to `t', `relative' or `visual' then line numbers are enabled in all
   ;; `prog-mode' and `text-mode' derivatives. If set to `relative', line
   ;; numbers are relative. If set to `visual', line numbers are also relative,
   ;; but only visual lines are counted. For example, folded lines will not be
   ;; counted and wrapped lines are counted as multiple lines.
   ;; This variable can also be set to a property list for finer control:
   ;; '(:relative nil
   ;;   :visual nil
   ;;   :disabled-for-modes dired-mode
   ;;                       doc-view-mode
   ;;                       markdown-mode
   ;;                       org-mode
   ;;                       pdf-view-mode
   ;;                       text-mode
   ;;   :size-limit-kb 1000)
   ;; When used in a plist, `visual' takes precedence over `relative'.
   ;; (default nil)
   dotspacemacs-line-numbers t

   ;; Code folding method. Possible values are `evil', `origami' and `vimish'.
   ;; (default 'evil)
   dotspacemacs-folding-method 'origami

   ;; If non-nil and `dotspacemacs-activate-smartparens-mode' is also non-nil,
   ;; `smartparens-strict-mode' will be enabled in programming modes.
   ;; (default nil)
   dotspacemacs-smartparens-strict-mode t

   ;; If non-nil smartparens-mode will be enabled in programming modes.
   ;; (default t)
   dotspacemacs-activate-smartparens-mode t

   ;; If non-nil pressing the closing parenthesis `)' key in insert mode passes
   ;; over any automatically added closing parenthesis, bracket, quote, etc...
   ;; This can be temporary disabled by pressing `C-q' before `)'. (default nil)
   dotspacemacs-smart-closing-parenthesis nil

   ;; Select a scope to highlight delimiters. Possible values are `any',
   ;; `current', `all' or `nil'. Default is `all' (highlight any scope and
   ;; emphasis the current one). (default 'all)
   dotspacemacs-highlight-delimiters 'all

   ;; If non-nil, start an Emacs server if one is not already running.
   ;; (default nil)
   dotspacemacs-enable-server t

   ;; Set the emacs server socket location.
   ;; If nil, uses whatever the Emacs default is, otherwise a directory path
   ;; like \"~/.emacs.d/server\". It has no effect if
   ;; `dotspacemacs-enable-server' is nil.
   ;; (default nil)
   dotspacemacs-server-socket-dir nil

   ;; If non-nil, advise quit functions to keep server open when quitting.
   ;; (default nil)
   dotspacemacs-persistent-server nil

   ;; List of search tool executable names. Spacemacs uses the first installed
   ;; tool of the list. Supported tools are `rg', `ag', `pt', `ack' and `grep'.
   ;; (default '("rg" "ag" "pt" "ack" "grep"))
   dotspacemacs-search-tools '("rg" "ag" "ack" "grep")

   ;; The backend used for undo/redo functionality. Possible values are
   ;; `undo-redo', `undo-fu' and `undo-tree' see also `evil-undo-system'.
   ;; Note that saved undo history does not get transferred when changing
   ;; your undo system from or to undo-tree. (default `undo-redo')
   dotspacemacs-undo-system 'undo-redo

   ;; Format specification for setting the frame title.
   ;; %a - the `abbreviated-file-name', or `buffer-name'
   ;; %t - `projectile-project-name'
   ;; %I - `invocation-name'
   ;; %S - `system-name'
   ;; %U - contents of $USER
   ;; %b - buffer name
   ;; %f - visited file name
   ;; %F - frame name
   ;; %s - process status
   ;; %p - percent of buffer above top of window, or Top, Bot or All
   ;; %P - percent of buffer above bottom of window, perhaps plus Top, or Bot or All
   ;; %m - mode name
   ;; %n - Narrow if appropriate
   ;; %z - mnemonics of buffer, terminal, and keyboard coding systems
   ;; %Z - like %z, but including the end-of-line format
   ;; If nil then Spacemacs uses default `frame-title-format' to avoid
   ;; performance issues, instead of calculating the frame title by
   ;; `spacemacs/title-prepare' all the time.
   ;; (default "%I@%S")
   dotspacemacs-frame-title-format "%I@%S"

   ;; Format specification for setting the icon title format
   ;; (default nil - same as frame-title-format)
   dotspacemacs-icon-title-format nil

   ;; Color highlight trailing whitespace in all prog-mode and text-mode derived
   ;; modes such as c++-mode, python-mode, emacs-lisp, html-mode, rst-mode etc.
   ;; (default t)
   dotspacemacs-show-trailing-whitespace t

   ;; Delete whitespace while saving buffer. Possible values are `all'
   ;; to aggressively delete empty line and long sequences of whitespace,
   ;; `trailing' to delete only the whitespace at end of lines, `changed' to
   ;; delete only whitespace for changed lines or `nil' to disable cleanup.
   ;; The variable `global-spacemacs-whitespace-cleanup-modes' controls
   ;; which major modes have whitespace cleanup enabled or disabled
   ;; by default.
   ;; (default nil)
   dotspacemacs-whitespace-cleanup 'changed

   ;; If non-nil activate `clean-aindent-mode' which tries to correct
   ;; virtual indentation of simple modes. This can interfere with mode specific
   ;; indent handling like has been reported for `go-mode'.
   ;; If it does deactivate it here.
   ;; (default t)
   dotspacemacs-use-clean-aindent-mode t

   ;; Accept SPC as y for prompts if non-nil. (default nil)
   dotspacemacs-use-SPC-as-y nil

   ;; If non-nil shift your number row to match the entered keyboard layout
   ;; (only in insert state). Currently supported keyboard layouts are:
   ;; `qwerty-us', `qwertz-de' and `querty-ca-fr'.
   ;; New layouts can be added in `spacemacs-editing' layer.
   ;; (default nil)
   dotspacemacs-swap-number-row nil

   ;; Either nil or a number of seconds. If non-nil zone out after the specified
   ;; number of seconds. (default nil)
   dotspacemacs-zone-out-when-idle nil

   ;; Run `spacemacs/prettify-org-buffer' when
   ;; visiting README.org files of Spacemacs.
   ;; (default nil)
   dotspacemacs-pretty-docs t

   ;; If nil the home buffer shows the full path of agenda items
   ;; and todos. If non-nil only the file name is shown.
   dotspacemacs-home-shorten-agenda-source nil

   ;; If non-nil then byte-compile some of Spacemacs files.
   dotspacemacs-byte-compile nil))

;; The warning-suppression settings that used to be repeated here are set
;; once at the top of `dotspacemacs/init'. They were duplicated verbatim,
;; and this copy ran later, so it quietly reinstated
;; `warning-minimum-level :emergency' no matter what the first copy said.

(defun dotspacemacs/user-env ()
  "Environment variables setup.
This function defines the environment variables for your Emacs session. By
default it calls `spacemacs/load-spacemacs-env' which loads the environment
variables declared in `~/.spacemacs.env' or `~/.spacemacs.d/.spacemacs.env'.
See the header of this file for more information."
  (spacemacs/load-spacemacs-env)
  )

(defun dotspacemacs/user-init ()
  "Initialization for user code:
This function is called immediately after `dotspacemacs/init', before layer
configuration.
It is mostly for variables that should be set before packages are loaded.
If you are unsure, try setting them in `dotspacemacs/user-config' first."
  (add-to-list 'load-path (expand-file-name "lisp" dotspacemacs-directory))
  (setq native-comp-async-report-warnings-errors 'silent)

  ;; Pre-declare evil-collection-binding-overrides to prevent a void-variable
  ;; error when dired-quick-sort configures itself before evil-collection loads.
  (defvar evil-collection-binding-overrides nil)

  ;; sayid (2026-07 build) renamed `sayid-traced-mode' to
  ;; `sayid-traced-tree-mode', but the clojure layer's sayid :config still
  ;; evilifies `sayid-traced-mode-map', so layer load reports:
  ;;   Error (use-package): sayid/:config: Symbol's value as variable is
  ;;   void: sayid-traced-mode-map
  ;; Aliasing the old name to the new map before sayid loads lets the layer's
  ;; form run.  Drop this once Spacemacs develop stops naming the old map.
  (defvaralias 'sayid-traced-mode-map 'sayid-traced-tree-mode-map)

  ;; Pre-empt origami's broken defface (daemon only).  Its spec interpolates
  ;; (face-attribute 'highlight :background) at LOAD time; under the daemon
  ;; there is no graphical frame yet, so that yields `unspecified', which is
  ;; not a legal :box colour, and layer load reports:
  ;;   Error (use-package): origami/:init: Invalid face box:
  ;;   :line-width, 1, :color, unspecified
  ;;
  ;; A Custom setting takes precedence over `face-defface-spec', so declaring
  ;; the face here -- user-init runs before layers load -- means origami's
  ;; spec is recorded but never applied, and the error never fires.  The
  ;; grey50 is only a placeholder to keep the face legal during startup;
  ;; `bds/fix-origami-fold-header-face' in user-config recomputes the real
  ;; theme colour as soon as a graphical frame exists.
  (custom-set-faces
   '(origami-fold-header-face ((t (:box (:line-width 1 :color "grey50"))))))
  ;; `dotspacemacs-enable-load-hints' is nil (see the comment there), but
  ;; autoloads files generated while it was enabled still contain
  ;; (add-to-list 'load-hints ...) forms. With the feature off, Spacemacs
  ;; never defvars `load-hints', so every one of those files would fail to
  ;; load with (void-variable load-hints) -- and a package whose autoloads
  ;; fail never reaches `load-path'. This defvar makes the stale forms
  ;; harmless no-ops; freshly generated autoloads will not contain them.
  (defvar load-hints nil)
  ;; Redirect package install messages to echo area/*Messages* so they don't
  ;; overlap with the release note in the spacemacs buffer
  (eval-after-load 'core-spacemacs-buffer
    '(progn
       (defun bds/package-install-message-p (msg)
         (and (stringp msg)
              (or (string-match-p "Found.*new package.*to install" msg)
                  (string-match-p "refreshing package archive" msg)
                  (string-match-p "installing package" msg)
                  (string-match-p "package(s) to update" msg)
                  (string-match-p "All packages are up to date" msg))))
       (defun bds/spacemacs-buffer-append-advice (orig-fun msg &optional messagebuf)
         (if (bds/package-install-message-p msg)
             (message "(Spacemacs) %s" (string-trim msg))
           (funcall orig-fun msg messagebuf)))
       (defun bds/spacemacs-buffer-replace-last-line-advice (orig-fun msg &optional messagebuf)
         (if (bds/package-install-message-p msg)
             (message "(Spacemacs) %s" (string-trim msg))
           (funcall orig-fun msg messagebuf)))
       (advice-add 'spacemacs-buffer/append :around #'bds/spacemacs-buffer-append-advice)
       (advice-add 'spacemacs-buffer/replace-last-line :around #'bds/spacemacs-buffer-replace-last-line-advice))))

;; =========================================================================
;; * dotspacemacs/user-config () *
;; =========================================================================

(defun dotspacemacs/user-config ()
  "Configuration for user code:
This function is called at the very end of Spacemacs startup, after layer
configuration.
Put your configuration code here, except for variables that should be set
before packages are loaded."

  ;; =======================================================================
  ;; ** 🩹 Shell Sanity (must stay first) **
  ;; =======================================================================
  ;;
  ;; A `shell-file-name' pointing at a binary that no longer exists is the
  ;; failure behind "Process shell exited abnormally with code 127". It is
  ;; not confined to terminals: the FIRST form in this function that shells
  ;; out signals `Searching for program: No such file or directory', which
  ;; Spacemacs catches as "Error in dotspacemacs/user-config" and then
  ;; SKIPS EVERYTHING BELOW IT. On this config that trap is
  ;; `keychain-refresh-environment' (see 🌍 System Environment), and the
  ;; visible symptom is not a shell error at all -- it is that none of the
  ;; personal key bindings exist, e.g. `SPC o' comes up empty. Hence
  ;; "must stay first": this has to run before the first shell-spawning
  ;; form, or it never runs at all.
  ;;
  ;; On Guix this is a standing hazard rather than a one-off. /etc/passwd
  ;; -- and therefore the SHELL that `.spacemacs.env' captured from it --
  ;; can name the shell by its /gnu/store/<hash>-profile path. Store paths
  ;; are per-generation, so the next `guix home reconfigure' followed by
  ;; `guix gc' deletes that exact binary while the passwd entry keeps
  ;; pointing at it. ~/.guix-home/profile is a symlink that follows
  ;; generations, so it is the only spelling that survives a reconfigure --
  ;; prefer it over any store path.
  ;;
  ;; This is also why the repair cannot live in `dotspacemacs/user-init':
  ;; Spacemacs loads `.spacemacs.env' AFTER user-init and before this
  ;; function, so a fix applied there would be overwritten by the stale
  ;; SHELL in that file.

  (defvar bds/shell-fallbacks
    (list (expand-file-name "~/.guix-home/profile/bin/zsh") ; guix, generation-stable
          "/opt/homebrew/bin/zsh"                           ; darwin, apple silicon
          "/usr/local/bin/zsh"                              ; darwin, intel
          "/bin/zsh"
          "/bin/bash")
    "Shells to fall back to, best first, when the configured one is missing.")

  (defun bds/repair-shell-file-name ()
    "Ensure Emacs and its subprocesses agree on a shell that exists.

Checks `shell-file-name' and the SHELL environment variable before
falling back to `bds/shell-fallbacks'. Both are checked because they can
disagree: Emacs derives `shell-file-name' from the environment it was
launched in, while `.spacemacs.env' calls `setenv' long afterwards, so
either one alone can be the dead one.

Sets all three of `shell-file-name', `explicit-shell-file-name' and SHELL
to the same value, so term/vterm/eat -- which consult different ones --
cannot arrive at different answers. This repairs rather than hardcodes: a
configured shell that is executable is left untouched, so machines with a
healthy passwd entry are unaffected. Returns the shell in use, or nil if
nothing was executable."
    (if (and (file-executable-p shell-file-name)
             (equal (getenv "SHELL") shell-file-name))
        ;; Healthy: touch nothing. Deliberately including the no-op case --
        ;; assigning even the value already in use would pin
        ;; `explicit-shell-file-name', which `shell' consults ahead of
        ;; $ESHELL, and quietly change behaviour on machines that never had
        ;; the problem.
        shell-file-name
      (let* ((candidates (append (list shell-file-name (getenv "SHELL"))
                                 bds/shell-fallbacks))
             (usable (seq-find (lambda (s) (and s (file-executable-p s)))
                               candidates)))
        (if (null usable)
            (message "⚠️ No usable shell found; tried: %s"
                     (mapconcat #'identity (delq nil candidates) ", "))
          (message "⚠️ Repaired shell to %s (was shell-file-name=%s SHELL=%s)"
                   usable shell-file-name (getenv "SHELL"))
          (setq shell-file-name usable
                explicit-shell-file-name usable)
          (setenv "SHELL" usable)
          usable))))

  (bds/repair-shell-file-name)

  ;; =======================================================================
  ;; ** 🔧 Configuration Flags **
  ;; =======================================================================

  ;; Set to t to enable experimental/testing features, nil to disable
  ;; (An older note here blamed infinite macro-evaluation from the defadvice
  ;; patching. That code never actually loaded -- see lisp/README-defadvice-patch.md
  ;; -- so it was not the cause. Root cause unknown; experiments are on.)
  (defvar bds/enable-experiments t
    "Enable experimental features in the testing zone.")

  ;; =======================================================================
  ;; ** 📋 Meta (use outline minor mode in elisp especially for user-config) **
  ;; =======================================================================

  ;; Use C-x c i for helm imenu to jump to a section

  (defun my-setup-imenu-outline ()
    "Add outline-style headings to imenu in Emacs Lisp mode."
    (setq-local outline-regexp ";; \\*+ ")
    (setq-local imenu-generic-expression
                '(;; ("Functions" "^\\s-*(defun \\([^( \n]+\\)" 1)
                  ;; ("Variables" "^\\s-*(def\\(var\\|const\\) \\([^( \n]+\\)" 2)
                  ("Sections" "^\\s-*;; \\*+\\s-+\\(.*?\\)\\s-*\\**\\s-*$" 1)))
    (outline-minor-mode 1))

  (add-hook 'emacs-lisp-mode-hook #'my-setup-imenu-outline)

  ;; Folding

  (add-hook 'emacs-lisp-mode-hook #'outline-minor-mode)
  (setq outline-regexp ";; \\*+ ")

  ;; ======================================================================
  ;; ** 🧪 Testing Zone **
  ;; ======================================================================

  ;; I add new code here and move it below when it seems to be working
  ;; or at least when I add the next new code
  ;;
  ;; WORKFLOW FOR NEW EXPERIMENTAL FEATURES:
  ;; 1. Add new experimental code in the condition-case block below
  ;; 2. Test the feature thoroughly
  ;; 3. When stable, move the code to its proper section in user-config
  ;; 4. Create a new section if needed (e.g., "📦 Package Configuration")
  ;; 5. Update commit message to note what was moved out and into Testing Zone
  ;; 6. Keep the condition-case wrapper for safety during testing
  ;; 7. If the experiment needs a package, call `bds/experiment-verify' after
  ;;    it -- and list every dependency from the package's Package-Requires
  ;;    header in `dotspacemacs-additional-packages', which does not resolve
  ;;    them for you
  ;;
  ;; CURRENT EXPERIMENTS:
  ;; - LLM section changes: Recent updates to LLM configuration (seems stable)
  ;; - (none pending)
  ;;
  ;; GRADUATED:
  ;; - claude-code-ide (2026-07-19): accepted after the load-hints fix; now
  ;;   in ** 🤖 LLM & AI Configuration **. It loads from a vendored clone:
  ;;   1. clean-install.sh clones the repo into ~/.spacemacs.d/local/
  ;;      (gitignored; ELPA is off-limits because Spacemacs prunes
  ;;      packages it did not install, and recipe/package-vc installs
  ;;      from inside this config hit eager macro-expansion recursion).
  ;;   2. `dotspacemacs-additional-packages' declares it with a string
  ;;      :location pointing at that clone -- NOT the symbol `local',
  ;;      which for dotfile-owned packages resolves to
  ;;      ~/.emacs.d/private/local/ and silently never reaches load-path.
  ;;      Spacemacs adds the string path to `load-path' before
  ;;      user-config runs.
  ;;   3. Deps (websocket, transient, web-server -- from Package-Requires)
  ;;      are declared alongside it, since local packages get no
  ;;      dependency resolution. The eat terminal backend is installed
  ;;      via the shell layer.

  ;; --- Verification helpers ---
  ;;
  ;; The condition-case below only catches code that *signals*. A
  ;; `use-package' form for a package that was never installed does not
  ;; signal: the :config body simply never runs, and the block still
  ;; reports success. Verify installation explicitly instead of trusting
  ;; the absence of an error.

  (defvar bds/experiment-failures nil
    "Experiments that did not take effect, newest first.
Each entry is a cons of (LABEL . REASON), populated by
`bds/experiment-verify' and drained by `bds/experiment-report'.")

  (defun bds/experiment--record-failure (label reason)
    "Record that experiment LABEL did not take effect, because REASON.
Single point of entry for `bds/experiment-failures', so the shape of an
entry is defined in exactly one place. Always returns nil, which is the
useful value for the callers below."
    (push (cons label reason) bds/experiment-failures)
    nil)

  (defun bds/experiment-require-executable (label program)
    "Verify that experiment LABEL has PROGRAM available to `call-process'.

PROGRAM is either an absolute path or a bare name looked up on
`exec-path'. This is deliberately stricter than \"the shell can run it\":
Emacs spawns binaries directly, so a shell *alias* or function -- which
only exists inside an interactive shell -- is invisible here, and a
package that shells out will fail at first use with a message far from
the real cause.

Records a failure rather than signalling, and returns non-nil when
PROGRAM is executable."
    (let ((resolved (if (file-name-absolute-p program)
                        (and (file-executable-p program) program)
                      (executable-find program))))
      (or resolved
          (bds/experiment--record-failure
           label (format "executable `%s' not found or not executable"
                         program)))))

  (defun bds/experiment-verify (label library &rest symbols)
    "Verify that experiment LABEL actually took effect.

LIBRARY is a string naming a library that must be installed and on
`load-path', e.g. \"claude-code-ide\". SYMBOLS are symbols expected to be
bound once LIBRARY loads; they are checked lazily via
`with-eval-after-load', so this never forces a deferred package to load
and never slows startup.

Records failures in `bds/experiment-failures' rather than signalling, so
one unverified experiment does not abort the others. Returns non-nil when
LIBRARY is installed."
    (if (not (locate-library library))
        (bds/experiment--record-failure
         label (format "package `%s' is not installed" library))
      (when symbols
        (with-eval-after-load (intern library)
          (let ((missing (seq-remove (lambda (sym) (or (fboundp sym) (boundp sym)))
                                     symbols)))
            (when missing
              (message "⚠️ Experiment %s loaded but these are unbound: %s"
                       label
                       (mapconcat #'symbol-name missing ", "))))))
      t))

  (defun bds/experiment-report ()
    "Report the outcome of this run's experiments.
Succeeds loudly or fails loudly -- never silently."
    (if bds/experiment-failures
        (progn
          (dolist (failure (reverse bds/experiment-failures))
            (message "⚠️ Experiment %s did not take effect: %s"
                     (car failure) (cdr failure)))
          (message "⚠️ Experimental config finished with %d unverified experiment(s)."
                   (length bds/experiment-failures)))
      (message "✅ Experimental config loaded successfully.")))

  (if bds/enable-experiments
      (condition-case err
          (progn
            (message "🧪 Running experimental config...")
            ;; Fresh slate, so re-evaluating this file does not accumulate
            ;; stale failures from a previous run
            (setq bds/experiment-failures nil)
            ;; ⬇ Put new or untested code here
            (require 'drift) ;; NOTE: This eventually belongs in ** 📦 Package Configuration **
            (setq drift-config-file "~/tmp/drift-sandbox/drift.toml")
            (setq drift-repo-dir "~/Repos/enveloped/eobsidian-drift/obsidian-drift")
            (evil-set-initial-state 'drift-mode 'emacs)
            ;; (empty -- claude-code-ide graduated to
            ;; ** 🤖 LLM & AI Configuration ** on 2026-07-19)

            ;; ✅ / ⚠️ Outcome
            (bds/experiment-report))
        (error
         (message "⚠️ Error in experimental config: %S" err)))
    (message "🧪 Experimental features disabled (set bds/enable-experiments to t to enable)"))

  ;; ======================================================================
  ;; ** 🌍 System Environment & Paths **
  ;; ======================================================================

  ;; Emacs inherits only the session's PATH, so anything the shell adds is
  ;; invisible to `call-process' unless copied in. The old guard here was
  ;; `(memq window-system '(mac ns x))', which is dead code on this machine:
  ;; a pgtk build under Wayland reports `pgtk', and in a daemon
  ;; `window-system' is nil until a frame exists. Cover both.
  (when (or (memq window-system '(mac ns x pgtk)) (daemonp))
    (setq exec-path-from-shell-variables '("PATH" "MANPATH" "CARGO_HOME" "RUSTUP_HOME"))
    (exec-path-from-shell-initialize))

  (defun bds/prepend-to-exec-path (directory)
    "Put DIRECTORY at the front of `exec-path' and of the PATH Emacs exports.
Both are needed: `exec-path' is what `executable-find' and `call-process'
consult, while the PATH environment variable is what subprocesses -- and
any shell they spawn -- inherit. Does nothing when DIRECTORY is missing
or already present, so this is harmless on machines that lack it and safe
to re-evaluate. Returns the expanded directory when it was added."
    (let ((expanded (directory-file-name (expand-file-name directory))))
      (when (and (file-directory-p expanded)
                 (not (member expanded exec-path)))
        (setq exec-path (cons expanded exec-path))
        (setenv "PATH" (concat expanded path-separator (getenv "PATH")))
        expanded)))

  ;; exec-path-from-shell alone is not enough on Guix. It asks a *login*
  ;; shell, and ~/.config/zsh/.zprofile sources /etc/profile and ~/.profile,
  ;; both of which rebuild PATH from the Guix profiles -- discarding the
  ;; ~/.local/bin and ~/bin entries that ~/.config/zsh/.zshenv prepended
  ;; earlier. Interactive non-login shells never hit .zprofile and so keep
  ;; them, which is why a binary like `claude' runs fine in a terminal yet
  ;; `executable-find' returns nil for it. Re-add the directories here
  ;; instead of depending on shell startup order.
  (mapc #'bds/prepend-to-exec-path '("~/.local/bin" "~/bin"))

  ;; this helps on macos to avoid using /var/folders
  (setenv "TMPDIR" "/tmp")
  (setq temporary-file-directory "/tmp/")

  (keychain-refresh-environment)

  (setq backup-directory-alist `(("." . "~/.emacs_backups"))
        backup-by-copying t    ; Don't clobber symlinks
        delete-old-versions t
        kept-new-versions 6
        kept-old-versions 2
        version-control t)     ; Use versioned backups

  (setq auth-sources '("~/.authinfo.gpg" "~/.authinfo" "~/.netrc"))


  ;; ======================================================================
  ;; ** 📦 Guix Integration (emacs-guix) **
  ;; ======================================================================

  ;; emacs-guix comes from the Guix Home profile (home/wayland.scm installs
  ;; "emacs-guix"), NOT from package.el: upstream warns a mixed Guix+MELPA
  ;; install desyncs the Scheme sources from the compiled .go files, and the
  ;; Guix build stays in ABI lockstep with guix itself. The Guix-installed
  ;; emacs-pgtk autoloads the profile's share/emacs/site-lisp, so no
  ;; load-path setup is needed here.
  ;;
  ;; MUST stay after the 🌍 System Environment section: `executable-find'
  ;; is only trustworthy once `bds/prepend-to-exec-path' has run. Guarded so
  ;; this same config still loads on machines without Guix (the Mac).
  ;; Succeeds loudly or fails loudly -- never silently. Full handoff notes
  ;; in docs/emacs-guix-setup.md.
  (if (executable-find "guix")
      (if (require 'guix nil t)
          ;; Editing Guix package definitions (.scm) gets the devel
          ;; commands (guix-devel-build-package-definition etc.).
          (add-hook 'scheme-mode-hook #'guix-devel-mode)
        (warn "emacs-guix: `guix' is on PATH but (require 'guix) failed.
Is emacs-guix in the home profile, and is this the Guix-installed Emacs?"))
    (message "emacs-guix: no `guix' on PATH; skipping (expected on macOS)"))


  ;; ======================================================================
  ;; ** 🍎 MacOS Specific Settings **
  ;; ======================================================================

  (when (eq system-type 'darwin)          ; mac specific settings
    ;; ---------- REMAP KEYS ----------
    ;; (setq mac-option-modifier 'alt)    ; not needed, I think
    (setq mac-command-modifier 'meta)
    (setq mac-option-modifier 'super)     ; make opt key do Super
    (setq mac-control-modifier 'control)  ; make Control key do Control
    (setq ns-function-modifier 'hyper)    ; make Fn key do Hyper
    ;; ---------- SCROLLING ----------    ; for trackpads
    (global-set-key [wheel-right] 'scroll-left)
    (global-set-key [wheel-left] 'scroll-right)
    ;; Enable smooth pixel scrolling
    (pixel-scroll-precision-mode 1)

    ;; Make scrolling "natural" (like macOS)
    (setq pixel-scroll-precision-use-momentum t)
    (setq mouse-wheel-scroll-amount '(1))  ;; fine-grained scroll
    (setq mouse-wheel-tilt-scroll t)

    ;; Invert the direction for "natural" scrolling
    (setq mouse-wheel-flip-direction t))

  (when (eq system-type 'darwin) ; mac specific settings
    (global-set-key "\M-`" 'other-frame)) ; act like other mac programs

  ;; ======================================================================
  ;; ** 💻 Shell & Terminal Configuration **
  ;; ======================================================================

  (defun my/shell-reminder-use-ghostel ()
    "Reminder to use ghostel instead of shell, then runs ghostel."
    (interactive)
    (message "⚠️ You're trying to use `M-x shell`. Giving you ghostel instead, `M-x ghostel`, for better performance.")
    (ghostel))

  (advice-add 'shell :override #'my/shell-reminder-use-ghostel)

  (push '("*shell*" :height 10 :position bottom) popwin:special-display-config)

  ;; Ghostel is the default terminal (libghostty-vt engine, same two-layer
  ;; design as vterm/eat but a more modern VT engine). The shell layer declares
  ;; and installs it from MELPA under `shell-enable-ghostel-support' (on by
  ;; default), so no `dotspacemacs-additional-packages' entry is needed; the
  ;; prebuilt native module downloads automatically on first `M-x ghostel'.
  ;; vterm stays installed as a fallback.
  (use-package ghostel
    :commands (ghostel ghostel-project ghostel-other)
    :config
    ;; Keep C-d deleting forward in Emacs rather than sending EOF, mirroring the
    ;; old vterm C-d tweak. Use C-c C-d when you actually want to send EOF.
    (define-key ghostel-semi-char-mode-map (kbd "C-d") #'delete-forward-char))

  ;; SPC ' toggles a Ghostel terminal in a bottom popup.
  ;; `ghostel' is not a valid `shell-default-shell' value, so the shell layer's
  ;; own `spacemacs/shell-pop-ghostel' takes the shell-pop slot instead -- it is
  ;; built by `make-shell-pop-command' when `shell-enable-ghostel-support' is on
  ;; (the default), honours `shell-default-height'/`shell-default-position', and
  ;; opens extra terminals with a numeric prefix (C-u opens in the current
  ;; window). Also reachable at its stock key, SPC a t s g.
  (spacemacs/set-leader-keys "'" #'spacemacs/shell-pop-ghostel)

  ;; Launch keys. SPC o is the user prefix (next to SPC o c for claude-code),
  ;; so SPC o t opens a fresh terminal; SPC p t opens one rooted at the current
  ;; project (via `ghostel-project'), sitting with the other SPC p project keys.
  (spacemacs/set-leader-keys
    "ot" #'ghostel
    "pt" #'ghostel-project)

  ;; do not allow vterm to rebind C-d (I still want to delete forward)
  (with-eval-after-load 'vterm
    (setq vterm-keymap-exceptions
          (remove "C-d" vterm-keymap-exceptions))
    (define-key vterm-mode-map (kbd "C-d") #'delete-forward-char))


  ;; ======================================================================
  ;; ** 📝 Org Mode Configuration **
  ;; ======================================================================

  (setq org-capture-templates
        '(("r" "Robotics Task" entry
           (file+headline "~/Org/home/robotics/summer2026.org" "Captured Tasks")
           "* TODO %^{Task description}
SCHEDULED: %^t
:PROPERTIES:
:CREATED: %U
:END:
%?"
           :empty-lines 1)

          ("j" "Robotics Journal" entry
           (file+datetree "~/Org/home/robotics/journal.org")
           "* %U - %^{Brief title}
%?
"
           :empty-lines 1)

          ("f" "Food" entry
           (file+datetree "~/Org/home/capture/food.org")
           "* %U - %^{Brief title}
%?
"
           :empty-lines 1)

          ("i" "Inbox (to categorize later)" entry
           (file+headline "~/Dropbox/home/org/capture/inbox.org" "📥 Inbox for Fleeting Ideas")
           "* %?\nEntered on %U\n"
           :empty-lines 1)))

  ;; Only hand org the agenda files that actually exist.  A missing entry
  ;; makes the agenda scan signal "No such file", and that error escapes into
  ;; whatever triggered the scan -- notably the *spacemacs* startup lists,
  ;; where `(agenda . 7)' aborts `spacemacs-buffer//do-insert-startupify-lists'
  ;; mid-render.  The abort skips the To-Do list, the footer, and
  ;; `spacemacs-buffer//center-startup-lists', which is why the splash lists
  ;; end up flush against the left margin (see the daemon re-centring fix
  ;; above for the other half of that story).
  ;;
  ;; The full intended set is kept below as the source of truth; the filter
  ;; runs once at startup, so after creating one of these files, restart Emacs
  ;; (or re-evaluate this form) for it to join the agenda.
  (setq org-agenda-files
        (seq-filter #'file-exists-p
                    (mapcar #'expand-file-name
                            '("~/Org/home/agenda/tasks.org"
                              "~/Org/home/agenda/personal.org"
                              "~/Org/home/robotics/summer2026.org"
                              "~/Org/home/capture/inbox.org"))))

  ;;; enable easy-templates in org-mode
  ;;; hopefully this makes '<s'+TAB create src blocks again
  (with-eval-after-load 'org (require 'org-tempo))
  (setq-default org-hide-leading-stars t)

  ;; to use org-link-jira-from-middle:
  ;; paste into a new line: PTS-XYZ-link title text here
  ;; place cursor between link and title, then run the macro
  (fset 'org-link-jira-from-middle
        [?\C-  ?\C-a ?\M-\\ ?\C-x ?\C-x ?\C-w ?\[ ?\[ ?\C-f ?\C-f backspace ?\C-b ?\C-y ?\C-  ?\M-b ?\M-b ?\C-w ?\C-y ?\C-f ?\[ ?\C-y ?\C-f ?\] ?\C-a tab])

  (add-hook 'org-mode-hook
            (lambda ()
              (add-hook 'before-save-hook 'org-align-all-tags nil 'local)
              (auto-fill-mode 1)
              ;; hide :PROPERTIES: drawers (LIM files carry one per block)
              (org-tidy-mode 1)))

  ;; lim-mode: hides #+LIM_* metadata lines and keeps drawers folded across
  ;; daemon-triggered auto-reverts. Loaded straight from the LIM repo (not
  ;; quelpa) so edits to lim-mode.el take effect without a package rebuild.
  (add-to-list 'load-path "~/Repos/enveloped/LIM/LIM/editors/emacs")
  (require 'lim-mode nil 'noerror)

  (defun durant/enable-lim-mode-in-lim-docs ()
    "Enable `lim-mode' in org buffers under the LIM workspace tree."
    (when (and (featurep 'lim-mode)
               buffer-file-name
               (string-prefix-p (expand-file-name "~/lim_docs/")
                                (expand-file-name buffer-file-name)))
      (lim-mode 1)))
  (add-hook 'org-mode-hook #'durant/enable-lim-mode-in-lim-docs)

  (defun durant/lim-toggle-metadata-visibility ()
    "Reveal or re-hide all LIM metadata in the current org buffer.
Toggles `lim-mode' (#+LIM_ keyword lines) and `org-tidy-mode'
(property drawers) together, keyed off lim-mode's current state."
    (interactive)
    (let ((reveal (bound-and-true-p lim-mode)))
      (lim-mode (if reveal -1 1))
      (org-tidy-mode (if reveal -1 1))
      (message (if reveal "LIM metadata revealed" "LIM metadata hidden"))))

  (spacemacs/declare-prefix "ol" "lim")
  (spacemacs/set-leader-keys
    "oll" #'durant/lim-toggle-metadata-visibility
    "olm" #'lim-mode
    "olp" #'org-tidy-mode)

  ;; ======================================================================
  ;; ** 🤖 LLM & AI Configuration **
  ;; ======================================================================

  ;; Useful to remember this in gptel-mode
  ;; C-c RET					gptel-send
  ;; for gptel, to format a new response, I just format everything manually:
  ;;   C-x h followed by M-q
  ;; ellama seems better at that, but these are slow compared to claude code

  ;; ollama-models: first model is default
  (let ((ollama-models '(qwen2.5-coder:14b-instruct-q4_k_m
                         deepseek-coder-v2
                         nous-hermes2-mixtral))
        (ollama-host "localhost:11434")) ;; yes, it spells llama
    (gptel-make-ollama "Ollama Local"
      :host ollama-host
      :stream t
      :models ollama-models)

    (setq
     gptel-model (car ollama-models)
     gptel-backend (gptel-make-ollama
                       (format "Ollama Local %s"
                               (mapconcat #'symbol-name ollama-models " or "))
                     :host ollama-host
                     :stream t
                     :models ollama-models)))

  ;; cody
  (use-package cody
    :commands (cody-login cody-restart cody-chat cody-mode)

    ;; Some common key bindings.
    :bind (("C-M-n" . cody-completion-cycle-next-key-dispatch)
           ("C-M-p" . cody-completion-cycle-prev-key-dispatch)
           ("M-TAB" . cody-completion-accept-key-dispatch)
           ("C-M-g" . cody-quit-key-dispatch))
    :init
    (setq cody--sourcegraph-host "sourcegraph.com") ; for clarity; this is the default.

    ;; cody--access-token is set in my ~/.authinfo.gpg
    (setopt cody-workspace-root "~/Repos/others/Tallyfor/balance") ; optional

    ;; for now cody seems to want this version of node
    (customize-set-variable 'cody-node-executable
                            (expand-file-name "~/.nvm/versions/node/v20.4.0/bin/node"))

    :config
    (defalias 'cody-start 'cody-login))

  ;; Claude Code in Emacs via the same MCP "IDE" protocol the VS Code
  ;; extension uses -- so Claude sees the active region, lsp/flycheck
  ;; diagnostics, and can call xref/imenu instead of grepping. Diffs land
  ;; in ediff rather than scrolling past in the terminal buffer.
  ;;
  ;; Loaded from a vendored clone in ~/.spacemacs.d/local/, declared in
  ;; `dotspacemacs-additional-packages' with a string :location. See the
  ;; comment there for why it is not an ELPA recipe and why the location
  ;; must be a string rather than the symbol `local'.

  ;; Guards for the --dangerously-skip-permissions flag set in the
  ;; use-package below. Easy to forget it is on, costly when forgotten:
  ;; every session launched from Emacs runs tools -- edits, shell, network --
  ;; without asking. Two guards, both derived from the live value of
  ;; `claude-code-ide-cli-extra-flags' so neither can drift from the setq:
  ;; a yes-or-no gate on the first launch of each Emacs session, and a
  ;; permanent header line in every bypassing Claude buffer. Wired up with
  ;; advice in :config.
  (defconst durant/claude-bypass-flag "--dangerously-skip-permissions"
    "CLI flag that disables Claude Code's per-tool permission prompts.")

  (defvar durant/claude-bypass-acknowledged nil
    "Non-nil once the bypass warning was acknowledged this Emacs session.
Toggling the flag clears it, so the gate asks again.")

  (defun durant/claude-bypass-active-p ()
    "Return non-nil if new Claude sessions will skip permission prompts."
    (and (boundp 'claude-code-ide-cli-extra-flags)
         (stringp claude-code-ide-cli-extra-flags)
         (string-match-p (regexp-quote durant/claude-bypass-flag)
                         claude-code-ide-cli-extra-flags)
         t))

  (defun durant/claude-bypass-toggle ()
    "Toggle Claude Code's permission bypass for the next new session.
Takes effect from the next launch onwards -- the flag is read at launch,
so already-running instances keep whatever mode they started in.  To
change it permanently, edit the `claude-code-ide-cli-extra-flags' setq
in ~/.spacemacs.d/init.el."
    (interactive)
    (setq claude-code-ide-cli-extra-flags
          (if (durant/claude-bypass-active-p)
              (string-trim
               (replace-regexp-in-string (regexp-quote durant/claude-bypass-flag) ""
                                         claude-code-ide-cli-extra-flags))
            (string-trim (concat claude-code-ide-cli-extra-flags
                                 " " durant/claude-bypass-flag)))
          durant/claude-bypass-acknowledged nil)
    (message "Claude Code: FOR NEXT NEW SESSION -- %s (running instances unchanged; flags: %S)"
             (if (durant/claude-bypass-active-p)
                 "BYPASS all permission prompts"
               "ask permission per tool")
             claude-code-ide-cli-extra-flags))

  (defun durant/claude-bypass-confirm (&rest _)
    "Require one acknowledgement per session before launching in bypass mode."
    (when (and (durant/claude-bypass-active-p)
               (not durant/claude-bypass-acknowledged))
      (unless (yes-or-no-p
               (concat
                (propertize "DANGER MODE" 'face 'error)
                ": Claude will run every tool -- edits, shell, network --\n"
                "without asking, in " (abbreviate-file-name default-directory) "\n"
                "  this session:  SPC o c d  (durant/claude-bypass-toggle)\n"
                "  one launch:    SPC o c m -> x  (set extra CLI flags)\n"
                "  permanently:   drop the setq in ~/.spacemacs.d/init.el\n"
                "Start Claude with permissions bypassed? "))
        (user-error "Cancelled; still in bypass mode -- SPC o c d turns it off"))
      (setq durant/claude-bypass-acknowledged t)))

  (defun durant/claude-bypass-header (buffer-and-process)
    "Add a bypass-mode header line to the buffer in BUFFER-AND-PROCESS.
Used as `:filter-return' advice, so it must return its argument: the
\(BUFFER . PROCESS) cons `claude-code-ide--create-terminal-session'
hands back to the session builder."
    (when (durant/claude-bypass-active-p)
      (let ((buffer (car-safe buffer-and-process)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq header-line-format
                  (list (propertize " ⚠ PERMISSIONS BYPASSED "
                                    'face '(:inherit error :inverse-video t))
                        (propertize "  no tool prompts -- SPC o c d to restore them"
                                    'face 'shadow)))))))
    buffer-and-process)

  (use-package claude-code-ide
    :config
    ;; `claude-code-ide-cli-path' is handed to `call-process', which spawns
    ;; the binary directly -- no shell, so no aliases and no PATH lookup
    ;; beyond `exec-path'. `executable-find' is therefore the source of
    ;; truth, and it only works because the System Environment section above
    ;; puts ~/.local/bin on `exec-path' (see the note there on Guix's
    ;; .zprofile clobbering PATH). Symptom when this is wrong: "Claude Code
    ;; CLI not available".
    ;;
    ;; The fallbacks are the two install locations Claude has used, newest
    ;; first: ~/.local/bin/claude is where the installer puts it now (on Guix
    ;; a launcher script, since there is no FHS /lib64 loader), and
    ;; ~/.claude/local/claude is the older layout still live on the Mac.
    (setq claude-code-ide-cli-path
          (or (executable-find "claude")
              (seq-find #'file-executable-p
                        (mapcar #'expand-file-name
                                '("~/.local/bin/claude"
                                  "~/.claude/local/claude")))
              (expand-file-name "~/.local/bin/claude")))
    ;; Loading the library is not enough: claude-code-ide shells out to the
    ;; CLI, so a missing or moved binary otherwise only surfaces on first
    ;; use, far from its cause. Warn at startup instead, reading back from
    ;; the variable so this cannot drift from the setq above.
    (unless (file-executable-p claude-code-ide-cli-path)
      (message "⚠️ claude-code-ide: CLI not executable at %s"
               claude-code-ide-cli-path))
    ;; ghostel: the libghostty-vt engine renders Claude's spinner reflow
    ;; without the redraw flicker eat exhibited here, and matches the default
    ;; terminal set in the Shell section. The eat-latency tuning below is kept
    ;; for when the backend is switched back to eat; it no-ops while eat is
    ;; unloaded (wrapped in `with-eval-after-load').
    (setq claude-code-ide-terminal-backend 'ghostel)
    ;; Sets CLAUDE_CODE_NO_FLICKER=1 in the CLI's launch environment, which
    ;; switches Claude to its flicker-free renderer. Necessary but not
    ;; sufficient: the remaining jitter is eat's, not Claude's -- the same
    ;; output is smooth in iTerm2 but flickers in eat, so the culprit is
    ;; eat's redraw rate faithfully painting every spinner frame.
    (setq claude-code-ide-no-flicker t)
    ;; Appended to every launch command (SPC o c c, resume, continue), so
    ;; sessions started from Emacs never stop to ask about tool use. Safe
    ;; enough here because these sessions always run against a git checkout I
    ;; control; skip this in any throwaway or untrusted directory. Guarded by
    ;; the acknowledgement gate and header line defined above -- SPC o c d
    ;; turns it off for the session, SPC o c m -> x for one launch. Both only
    ;; last until restart, since this setq runs on every startup.
    (setq claude-code-ide-cli-extra-flags durant/claude-bypass-flag)
    ;; eat repaints up to 1/eat-maximum-latency times a second (default
    ;; 0.033 ~= 30fps). Slowing it to ~10fps coalesces the intermediate
    ;; spinner frames so the reflow never reaches the screen. eat owns these
    ;; vars, so set them once eat is actually loaded rather than racing its
    ;; defcustom defaults.
    ;;
    ;; eat-maximum-latency alone wasn't enough: eat-minimum-latency is the
    ;; floor between redisplays (default 0.008), so short output bursts still
    ;; slipped through and flickered. Raising it to 0.02 makes eat wait a
    ;; touch longer before the first repaint, batching those bursts too. Both
    ;; docstrings explicitly say to increase these when the terminal flickers.
    (with-eval-after-load 'eat
      (setq eat-minimum-latency 0.02
            eat-maximum-latency 0.1))
    ;; `--start-session' is the single funnel for claude-code-ide, -resume and
    ;; -continue, so one gate covers all three. The header line is attached
    ;; where the terminal buffer is born, before the session struct is built.
    (advice-add 'claude-code-ide--start-session :before
                #'durant/claude-bypass-confirm)
    (advice-add 'claude-code-ide--create-terminal-session :filter-return
                #'durant/claude-bypass-header)
    ;; Exposes xref/imenu/project as MCP tools to Claude
    (claude-code-ide-emacs-tools-setup)
    ;; SPC o is the prefix Spacemacs reserves for user bindings;
    ;; SPC a c is already the built-in chat prefix (slack/irc/jabber)
    (spacemacs/declare-prefix "oc" "claude-code")
    (spacemacs/set-leader-keys
      "occ" #'claude-code-ide
      "ocr" #'claude-code-ide-resume
      "ocm" #'claude-code-ide-menu
      "ocs" #'claude-code-ide-send-prompt
      "ocd" #'durant/claude-bypass-toggle))

  ;; GitHub Copilot with Next Edit Suggestions (NES) - Cursor-like experience
  (use-package copilot
    :defer t
    :hook ((prog-mode . copilot-mode)
           (prog-mode . copilot-nes-mode))
    :init
    ;; Disable company inline previews so they don't collide with Copilot overlays
    (with-eval-after-load 'company
      (delq 'company-preview-if-just-one-frontend company-frontends))
    :config
    (require 'copilot-nes)

    ;; Cursor-like Tab:
    ;; 1. If Next Edit Suggestion (NES) is pending:
    ;;    - First Tab jumps to the edit location (if far away) so you can review the diff.
    ;;    - Second Tab (or Tab when already there) applies the replacement/insertion/deletion.
    ;; 2. If standard Copilot inline ghost-text completion is pending:
    ;;    - Tab accepts the completion.
    ;; 3. If Company popup is active:
    ;;    - Tab completes the selected candidate.
    ;; 4. Otherwise:
    ;;    - Standard indentation / tab.
    (defun my/copilot-tab-dwim ()
      "Accept NES edit or Copilot completion if available, else standard Tab."
      (interactive)
      (cond
       ;; 1. Next Edit Suggestion (NES)
       ((and (bound-and-true-p copilot-nes-mode)
             (bound-and-true-p copilot-nes--edit))
        (copilot-nes-accept))
       ;; 2. Inline ghost text completion
       ((and (bound-and-true-p copilot-mode)
             (copilot--overlay-visible))
        (copilot-accept-completion))
       ;; 3. Company candidate active
       ((and (bound-and-true-p company-mode)
             (bound-and-true-p company-candidates))
        (company-complete-selection))
       ;; 4. Fallback indentation
       (t
        (indent-for-tab-command))))

    ;; Keybindings for Copilot completions
    (define-key copilot-completion-map (kbd "<tab>") #'my/copilot-tab-dwim)
    (define-key copilot-completion-map (kbd "TAB") #'my/copilot-tab-dwim)
    (define-key copilot-completion-map (kbd "C-<tab>") #'copilot-accept-completion-by-word)
    (define-key copilot-completion-map (kbd "C-TAB") #'copilot-accept-completion-by-word)

    ;; In Evil states: ensure Tab works smoothly in both insert and normal states
    (with-eval-after-load 'evil
      ;; Insert state: DWIM tab
      (evil-define-key 'insert 'global (kbd "<tab>") #'my/copilot-tab-dwim)
      (evil-define-key 'insert 'global (kbd "TAB") #'my/copilot-tab-dwim)
      ;; Normal state: if a NES edit is waiting, Tab will jump to / accept it
      (evil-define-key 'normal 'global (kbd "<tab>")
        '(menu-item "" copilot-nes-accept :filter (lambda (cmd) (when copilot-nes--edit cmd))))
      (evil-define-key 'normal 'global (kbd "TAB")
        '(menu-item "" copilot-nes-accept :filter (lambda (cmd) (when copilot-nes--edit cmd)))))

    ;; Leader key bindings under SPC o a (ai / copilot)
    (defalias 'copilot-nes-request #'copilot-nes--request)
    (spacemacs/declare-prefix "oa" "copilot")
    (spacemacs/set-leader-keys
      "oac" #'copilot-complete
      "oae" #'copilot-nes-mode
      "oan" #'copilot-nes-request
      "oar" #'copilot-nes-request
      "oas" #'copilot-install-server
      "oal" #'copilot-login
      "oad" #'copilot-diagnose))

  ;; ======================================================================
  ;; ** 🌐 Web Browser Configuration **
  ;; ======================================================================

  (if (featurep 'xwidget-internal)
      (progn
        (defun my-xwidget-webkit-display-right (url &optional new-session)
          "Open xwidget-webkit browser in a window split to the right."
          (let ((new-window (split-window-right)))
            (select-window new-window) ;; Switch to the right-hand window
            ;; Create a new xwidget buffer and display the URL in it
            (let ((xwidget-buffer (get-buffer-create "*xwidget-webkit*")))
              (with-current-buffer xwidget-buffer
                (xwidget-webkit-mode)) ;; Ensure the buffer is in xwidget-webkit-mode
              (set-window-buffer new-window xwidget-buffer) ;; Attach buffer to the right window
              (xwidget-webkit-browse-url url new-session)
              (select-window new-window)))) ;; Ensure focus stays on the right window
        (setq browse-url-browser-function #'my-xwidget-webkit-display-right))
    (setq browse-url-browser-function #'browse-url-default-browser))

  ;; Open a URL on any system: `browse-url' dispatches to whichever
  ;; `browse-url-browser-function' was chosen above (embedded xwidget pane
  ;; when available, otherwise the system's default browser).
  (spacemacs/set-leader-keys "ow" #'browse-url)

  ;; ======================================================================
  ;; ** 🎨 Theme & Appearance **
  ;; ======================================================================

  ;; set theme based on (darwin) system from emacs-plus
  (defun my/apply-theme (appearance)
    "Load theme, taking current system APPEARANCE into consideration."
    (mapc #'disable-theme custom-enabled-themes)
    (pcase appearance
      ('light (condition-case err
                  (load-theme bds/light-theme t)
                (error (message "Failed to load light theme: %s" err))))
      ('dark (condition-case err
                 (load-theme bds/dark-theme t)
               (error (message "Failed to load dark theme: %s" err))))))

  ;; Set up automatic theme switching based on system appearance
  (when (and (eq system-type 'darwin) window-system)
    (add-hook 'ns-system-appearance-change-functions #'my/apply-theme)
    ;; Apply initial theme if ns-appearance is available
    (when (fboundp 'ns-appearance)
      (my/apply-theme (ns-appearance))))

  ;; Removed 2026-12-04: `my/fontify-after-change' (added in 4b0435a) ran
  ;; `font-lock-ensure' synchronously on every edit in every buffer.  jit-lock
  ;; already refontifies changed text, and forcing it made markdown buffers
  ;; with many backticks lag on each keystroke.  See the markdown section below.

  ;; --- Repair origami's fold-header face under the daemon ---------------
  ;;
  ;; Symptom, in the emacs daemon's log at every startup:
  ;;   Error (use-package): origami/:init: Invalid face box:
  ;;   :line-width, 1, :color, unspecified
  ;;
  ;; Cause: origami's defface interpolates the CURRENT value of
  ;; (face-attribute 'highlight :background) into a :box spec at LOAD time.
  ;; A daemon starts with no graphical frame -- (frame-list) holds a single
  ;; text-terminal frame, `framep' => t -- so the theme's colours are not
  ;; realized yet and that lookup returns `unspecified'.  `unspecified' is
  ;; not a legal :box colour, so the defface is baked permanently broken:
  ;;   (:box (:line-width 1 :color unspecified) :background unspecified)
  ;; Nothing recomputes it later, so every frame thereafter inherits it.
  ;;
  ;; This only bites the daemon.  A plain `emacs' has a real frame before
  ;; origami loads, so `highlight' resolves and the spec is fine -- which is
  ;; why it never showed up before the shepherd emacs service existed.
  ;;
  ;; Fix: recompute the face the first time a graphical frame appears, when
  ;; the theme is finally realized.  Both hooks are needed -- the server one
  ;; covers `emacsclient -c', the general one covers frames made any other
  ;; way -- and the guards make it a no-op on terminal frames and idempotent
  ;; across the many frames a session creates.
  (defun bds/fix-origami-fold-header-face (&optional frame)
    "Recompute `origami-fold-header-face' for FRAME once colours are real.
Does nothing on a text terminal, or before `highlight' resolves."
    (let ((frame (or frame (selected-frame))))
      (when (and (facep 'origami-fold-header-face)
                 (display-graphic-p frame))
        (let ((bg (face-attribute 'highlight :background frame)))
          (unless (eq bg 'unspecified)
            (set-face-attribute 'origami-fold-header-face frame
                                :box (list :line-width 1 :color bg)
                                :background bg))))))

  (add-hook 'server-after-make-frame-hook #'bds/fix-origami-fold-header-face)
  (add-hook 'after-make-frame-functions #'bds/fix-origami-fold-header-face)

  ;; --- Re-center the startup buffer under the daemon --------------------
  ;;
  ;; Symptom: the *spacemacs* splash -- banner, title, version line, startup
  ;; lists -- hugs the left of the window instead of being centred.
  ;;
  ;; Cause: the splash is not centred by any display property; Spacemacs
  ;; bakes literal padding spaces into the buffer, sized from
  ;; `spacemacs-buffer--window-width', i.e. the width of the window that
  ;; existed when the buffer was drawn.  In a daemon that is the invisible
  ;; text-terminal frame F1, so the padding is computed for 80 columns and
  ;; stays that way in every (much wider) `emacsclient -c' frame.
  ;;
  ;; Spacemacs normally self-heals: `core-spacemacs-buffer.el' uses
  ;; `window-setup-hook' to install `spacemacs-buffer//resize-on-hook' on
  ;; `window-configuration-change-hook', which redraws the buffer at the new
  ;; width whenever a window is resized (`dotspacemacs-startup-buffer-
  ;; responsive' is t above).  But `window-setup-hook' never runs in a
  ;; daemon, so that hook is never installed and nothing recomputes the
  ;; padding when a real frame finally appears.
  ;;
  ;; Fix: install the resize hook ourselves, and redraw once per new client
  ;; frame.  `add-hook' is idempotent for a symbol, so the repeated add is
  ;; harmless; the `get-buffer-window' guard looks only at the new frame, so
  ;; we refresh only when the splash is actually on screen there and never
  ;; yank the user away from whatever buffer they asked for.
  (defun bds/recenter-spacemacs-buffer-on-new-frame ()
    "Redraw the *spacemacs* splash for the frame that just appeared."
    (add-hook 'window-configuration-change-hook
              #'spacemacs-buffer//resize-on-hook)
    (when (get-buffer-window spacemacs-buffer-name)
      (spacemacs-buffer/refresh)))

  (when (daemonp)
    (add-hook 'server-after-make-frame-hook
              #'bds/recenter-spacemacs-buffer-on-new-frame))

  ;; ======================================================================
  ;; ** 🔐 Security & Authentication **
  ;; ======================================================================

  ;; use ~/.authinfo.gpg with emacs
  (require 'epa-file)
  ;; (epa-file-enable) ;; already enabled by spacemacs?
  (setq epa-file-select-keys nil)
  (when (file-exists-p "/usr/local/MacGPG2/bin/gpg2") ;; macos at least for now
    (custom-set-variables
     '(epg-gpg-program "/usr/local/MacGPG2/bin/gpg2")))
  ;; (epa-file-enable) ;; this is already enabled it seems

  ;; ======================================================================
  ;; ** ☕ Clojure Development **
  ;; ======================================================================

  ;; clojure
  (setq clojure-enable-fancify-symbols t)

  (defalias 'u/pretty
    (kmacro "C-w ( u / p r e t t y SPC C-y \)"))

  ;; ----------------------------------------------------------------------------
  ;; adding a spinner during cider--completing-read-host

  (defvar cider--completing-read-spinner nil
    "Spinner object for `cider--completing-read-host'.")

  (defun cider--completing-read-spinner-start (&rest _args)
    "Advice to start a spinner before `cider--completing-read-host'."
    (unless (and cider--completing-read-spinner
                 (spinner--active-p cider--completing-read-spinner))
      ;; Ensure spinner type is valid
      (setq cider--completing-read-spinner (spinner-create 'rotating-line t)))
    (message "About to set host")
    (spinner-start cider--completing-read-spinner))

  (defun cider--completing-read-spinner-stop (&rest _args)
    "Advice to stop the spinner after `cider--completing-read-host'."
    (when (and cider--completing-read-spinner
               (spinner--active-p cider--completing-read-spinner))
      (spinner-stop cider--completing-read-spinner)
      (setq cider--completing-read-spinner nil)
      (message "Host is set. Searching for a port...")))

  (defun spinner--timer-function (spinner)
    "Function called to update SPINNER. Includes check for valid frames."
    (let ((buffer (spinner--buffer spinner)))
      (if (or (not (spinner--active-p spinner))
              (and buffer (not (buffer-live-p buffer))))
          (spinner-stop spinner)
        ;; Ensure frames are valid before proceeding
        (let ((frames (spinner--frames spinner)))
          (when frames ;; Proceed only if frames are not nil
            ;; Increment counter safely
            (cl-callf (lambda (x) (if (< x 0)
                                      (1+ x)
                                    (% (1+ x) (length frames))))
                (spinner--counter spinner))
            ;; Update mode-line
            (if (buffer-live-p buffer)
                (with-current-buffer buffer
                  (force-mode-line-update))
              (force-mode-line-update)))))))

  ;; Add advice around `cider--completing-read-host`
  (advice-add 'cider--completing-read-host :before #'cider--completing-read-spinner-start)
  (advice-add 'cider--completing-read-host :after #'cider--completing-read-spinner-stop)

  ;; ----------------------------------------------------------------------------
  ;; jack in, then load this buffer and focus the REPL once it is connected.
  ;; Jack-in is asynchronous, so the follow-up runs from `cider-connected-hook'.

  (defun my/cider-jack-in-and-focus ()
    "Jack in, then load the originating buffer and focus the REPL once connected."
    (interactive)
    (let ((source-buffer (current-buffer)))
      (letrec ((on-connected
                (lambda ()
                  (remove-hook 'cider-connected-hook on-connected)
                  (when (buffer-live-p source-buffer)
                    (with-current-buffer source-buffer
                      (cider-load-buffer)
                      (cider-switch-to-repl-buffer))))))
        (add-hook 'cider-connected-hook on-connected)
        ;; respects `cider-preferred-build-tool' / .dir-locals
        (cider-jack-in-clj nil))))

  (spacemacs/set-leader-keys-for-major-mode 'clojure-mode
    "'" #'my/cider-jack-in-and-focus)

  ;; M-o: personal prefix for the CIDER commands I reach for most.
  ;; Bound in Clojure source buffers and in the REPL; which-key shows the labels.
  (defvar-keymap my/cider-command-map
    :doc "Personal CIDER commands, under M-o."
    :prefix 'my/cider-command-map
    "j" '("jack in + focus REPL" . my/cider-jack-in-and-focus)
    "c" '("connect to running nREPL" . cider-connect-clj)
    "z" '("switch to REPL" . cider-switch-to-repl-buffer)
    "l" '("load buffer" . cider-load-buffer)
    "n" '("set REPL ns" . cider-repl-set-ns)
    "r" '("restart REPL" . cider-restart)
    "q" '("quit REPL" . cider-quit))

  (with-eval-after-load 'clojure-mode
    (keymap-set clojure-mode-map "M-o" 'my/cider-command-map))
  (with-eval-after-load 'cider-repl
    (keymap-set cider-repl-mode-map "M-o" 'my/cider-command-map))

  ;; ======================================================================
  ;; ** 🐍 Python Development **
  ;; ======================================================================

  (add-hook 'live-py-mode-hook (lambda ()
                                 (progn
                                   (setq-default live-py-version (executable-find "python"))
                                   (live-py-update-all))))

  (defun my-after-save-actions ()
    "Used in `after-save-hook'."
    (if (string= "py" (file-name-extension (buffer-name)))
        (if (member "Makefile" (projectile-current-project-files))
            (let ((default-directory (projectile-project-root))
                  (can-lint-p
                   (not (string= "" (shell-command-to-string "grep lint: Makefile"))))
                  (can-test-p
                   (not (string= "" (shell-command-to-string "grep test: Makefile")))))
              (if can-lint-p
                  (comint-send-string (get-buffer-process (shell)) "make lint\n")))
          ;; (if can-test-p
          ;;     (Comint-send-string (get-buffer-process (shell)) "make test\n"))
          )))

  (add-hook 'after-save-hook 'my-after-save-actions)

  ;; Clean up whitespace on save in programming modes
  (add-hook 'prog-mode-hook
            (lambda ()
              (add-hook 'before-save-hook #'whitespace-cleanup nil t)))

  ;; ======================================================================
  ;; ** 🕸️ Web Development **
  ;; ======================================================================

  ;; react layer and relevant to web
  (setq-default
   ;; js2-mode
   ;; js2-basic-offset 2 ;; this is elsewhere aliased to js-indent-level
   ;; web-mode
   css-indent-offset 2
   web-mode-markup-indent-offset 2
   web-mode-css-indent-offset 2
   web-mode-code-indent-offset 2
   web-mode-attr-indent-offset 2)
  (eval-after-load 'web-mode
    '(progn
       (add-hook 'web-mode-hook #'add-node-modules-path)))

  (add-hook 'web-mode-hook
            (lambda ()
              (add-hook 'before-save-hook 'prettier nil 'make-it-local)))

  ;; ======================================================================
  ;; ** 📁 File Types & Modes **
  ;; ======================================================================

  ;; Major modes
  (add-to-list 'auto-mode-alist '("\\.libsonnet\\'" . jsonnet-mode))
  (add-to-list 'auto-mode-alist '("\\.scm\\'" . lisp-mode))
  ;; Civet has no mode upstream; lisp/civet-mode.el borrows js-mode's
  ;; highlighting without running js-mode-hook (LSP/eslint/prettier).
  (autoload 'civet-mode "civet-mode" "Major mode for Civet files." t)
  (add-to-list 'auto-mode-alist '("\\.civet\\'" . civet-mode))

  ;; Minor modes
  (add-to-list 'auto-minor-mode-alist '("\\.ino\\'" . arduino-cli-mode))

  ;; ======================================================================
  ;; ** 🔍 Search & Navigation **
  ;; ======================================================================

  ;; work-around
  (use-package helm-rg
    :config (setq helm-rg-default-directory 'git-root))

  ;; ======================================================================
  ;; ** 🪟 Window & Buffer Management **
  ;; ======================================================================

  ;; Use a more reliable Magit display function
  (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (setq projectile-switch-project-action 'magit-status)

  ;; 2024 how did I live so long w/out these
  (global-set-key (kbd "M-m <") 'eyebrowse-prev-window-config)
  (global-set-key (kbd "M-m >") 'eyebrowse-next-window-config)

  (global-set-key (kbd "C-x 4 o") 'switch-to-buffer-other-window-return)
  (global-set-key (kbd "C-x 4 k") 'kill-buffer-other-window)

  (require 'windmove)

  (defun win-swap-horizontal ()
    "Swap windows left/right using buffer-move.el"
    (interactive)
    (if (null (windmove-find-other-window 'right))
        (buf-move-left) (buf-move-right)))

  (global-set-key (kbd "C-c h") 'win-swap-horizontal)

  (defun win-swap-vertical ()
    "Swap windows up/down using buffer-move.el"
    (interactive)
    (if (null (windmove-find-other-window 'above))
        (buf-move-down) (buf-move-up)))

  (global-set-key (kbd "C-c v") 'win-swap-vertical)

  (defun switch-to-buffer-other-window-return ()
    "Like `switch-to-buffer-other-window`, but return to original buffer."
    (interactive)
    (switch-to-buffer-other-window (other-buffer))
    (other-window 1))

  (defun kill-buffer-other-window ()
    "Kill the buffer in the other window.
      I usually work with 2 windows side by side so when I do anything
      that opens a buffer in the other window (eg. looking at a function
      definition), I'll want to kill it after when I'm done. That's when
      I use kill-buffer-other-window."
    (interactive)
    (other-window 1)
    (kill-buffer (current-buffer))
    (other-window 1))

  ;; toggle-window-split
  ;; See https://www.emacswiki.org/emacs/ToggleWindowSplit
  (defun toggle-window-split ()
    (interactive)
    (if (= (count-windows) 2)
        (let* ((this-win-buffer (window-buffer))
               (next-win-buffer (window-buffer (next-window)))
               (this-win-edges (window-edges (selected-window)))
               (next-win-edges (window-edges (next-window)))
               (this-win-2nd (not (and (<= (car this-win-edges)
                                           (car next-win-edges))
                                       (<= (cadr this-win-edges)
                                           (cadr next-win-edges)))))
               (splitter
                (if (= (car this-win-edges)
                       (car (window-edges (next-window))))
                    'split-window-horizontally
                  'split-window-vertically)))
          (delete-other-windows)
          (let ((first-win (selected-window)))
            (funcall splitter)
            (if this-win-2nd (other-window 1))
            (set-window-buffer (selected-window) this-win-buffer)
            (set-window-buffer (next-window) next-win-buffer)
            (select-window first-win)
            (if this-win-2nd (other-window 1))))))

  (global-set-key (kbd "C-x |") 'toggle-window-split)

  (require 'cl-lib)

  (defun rotate-windows--center (window)
    "Return the (center-x . center-y) coordinates of WINDOW."
    (let ((edges (window-edges window)))
      (cons (/ (+ (nth 0 edges) (nth 2 edges)) 2.0)
            (/ (+ (nth 1 edges) (nth 3 edges)) 2.0))))

  (defun rotate-windows--sort-clockwise (windows)
    "Sort WINDOWS in clockwise order around their centroid."
    (if (<= (length windows) 2)
        ;; For 2 windows: sort top-to-bottom, then left-to-right
        (sort (copy-sequence windows)
              (lambda (w1 w2)
                (let ((e1 (window-edges w1))
                      (e2 (window-edges w2)))
                  (if (= (nth 1 e1) (nth 1 e2))
                      (< (nth 0 e1) (nth 0 e2))
                    (< (nth 1 e1) (nth 1 e2))))))
      (let* ((centers (mapcar (lambda (w) (cons w (rotate-windows--center w))) windows))
             (avg-x (/ (apply '+ (mapcar (lambda (c) (car (cdr c))) centers))
                       (float (length windows))))
             (avg-y (/ (apply '+ (mapcar (lambda (c) (cdr (cdr c))) centers))
                       (float (length windows))))
             (all-same-y (let ((y0 (cdr (cdr (car centers)))))
                           (cl-every (lambda (c) (< (abs (- (cdr (cdr c)) y0)) 0.5)) centers)))
             (all-same-x (let ((x0 (car (cdr (car centers)))))
                           (cl-every (lambda (c) (< (abs (- (car (cdr c)) x0)) 0.5)) centers))))
        (cond
         (all-same-y
          ;; Collinear horizontal row: left to right is clockwise
          (sort (copy-sequence windows) (lambda (w1 w2) (< (car (window-edges w1)) (car (window-edges w2))))))
         (all-same-x
          ;; Collinear vertical column: top to bottom is clockwise
          (sort (copy-sequence windows) (lambda (w1 w2) (< (cadr (window-edges w1)) (cadr (window-edges w2))))))
         (t
          ;; Polar angle around centroid: atan2(dy, dx) ascending from -pi to pi (clockwise on screen)
          (sort (copy-sequence windows)
                (lambda (w1 w2)
                  (let* ((c1 (cdr (assq w1 centers)))
                         (c2 (cdr (assq w2 centers)))
                         (a1 (atan (- (cdr c1) avg-y) (- (car c1) avg-x)))
                         (a2 (atan (- (cdr c2) avg-y) (- (car c2) avg-x))))
                    (< a1 a2)))))))))

  (defun rotate-windows--two-windows (direction &optional count)
    "Rotate 2 windows in DIRECTION (:clockwise or :counter-clockwise).
Horizontal split becomes vertical and vertical becomes horizontal.
Focus follows the active buffer to its new position."
    (let* ((windows (cl-remove-if 'window-dedicated-p (window-list)))
           (w1 (car windows))
           (w2 (cadr windows))
           (e1 (window-edges w1))
           (e2 (window-edges w2))
           (side-by-side (not (= (car e1) (car e2))))
           (first-win (if side-by-side
                          (if (< (car e1) (car e2)) w1 w2)
                        (if (< (cadr e1) (cadr e2)) w1 w2)))
           (second-win (if (eq first-win w1) w2 w1))
           (cur-win (selected-window))
           (cur-is-first (eq cur-win first-win))
           (s1 (window-state-get first-win))
           (s2 (window-state-get second-win))
           (effective-steps (pcase direction
                              (:clockwise (mod (or count 1) 4))
                              (:counter-clockwise (mod (- (or count 1)) 4)))))
      (if (= effective-steps 0)
          (message "No rotation (count is multiple of 4)")
        (if (/= (count-windows) 2)
            ;; If there are other (dedicated) windows, preserve layout and swap states
            (let ((step (mod effective-steps 2)))
              (when (= step 1)
                (window-state-put s2 first-win)
                (window-state-put s1 second-win)
                (select-window (if cur-is-first second-win first-win))))
          (let (new-first-state new-second-state new-side-by-side)
            (cond
             (side-by-side
              (pcase effective-steps
                (1 (setq new-side-by-side nil
                         new-first-state s1
                         new-second-state s2))
                (2 (setq new-side-by-side t
                         new-first-state s2
                         new-second-state s1))
                (3 (setq new-side-by-side nil
                         new-first-state s2
                         new-second-state s1))))
             (t ;; stacked
              (pcase effective-steps
                (1 (setq new-side-by-side t
                         new-first-state s2
                         new-second-state s1))
                (2 (setq new-side-by-side nil
                         new-first-state s2
                         new-second-state s1))
                (3 (setq new-side-by-side t
                         new-first-state s1
                         new-second-state s2)))))
            (delete-other-windows first-win)
            (let* ((new-w1 (selected-window))
                   (new-w2 (if new-side-by-side
                               (split-window-right)
                             (split-window-below))))
              (window-state-put new-first-state new-w1)
              (window-state-put new-second-state new-w2)
              (let ((s1-win (if (eq new-first-state s1) new-w1 new-w2))
                    (s2-win (if (eq new-first-state s1) new-w2 new-w1)))
                (select-window (if cur-is-first s1-win s2-win)))))))))

  (defun rotate-windows--detect-3-window-layout (windows)
    "Detect if WINDOWS form a 1-main + 2-sub layout.
Returns (:layout-type w-main w-sub1 w-sub2) or nil."
    (let* ((edges-list (mapcar 'window-edges windows))
           (frame-l (apply 'min (mapcar 'car edges-list)))
           (frame-t (apply 'min (mapcar 'cadr edges-list)))
           (frame-r (apply 'max (mapcar 'caddr edges-list)))
           (frame-b (apply 'max (mapcar 'cadddr edges-list))))
      (cl-some
       (lambda (w)
         (let ((e (window-edges w))
               (others (remove w windows)))
           (cond
            ;; main-left: (left | (top / bottom))
            ((and (= (nth 0 e) frame-l)
                  (= (nth 1 e) frame-t)
                  (= (nth 3 e) frame-b)
                  (< (nth 2 e) frame-r))
             (let ((sub-t (if (< (nth 1 (window-edges (car others)))
                                 (nth 1 (window-edges (cadr others))))
                              (car others) (cadr others)))
                   (sub-b (if (< (nth 1 (window-edges (car others)))
                                 (nth 1 (window-edges (cadr others))))
                              (cadr others) (car others))))
               (list :main-left w sub-t sub-b)))
            ;; main-right: ((top / bottom) | right)
            ((and (= (nth 2 e) frame-r)
                  (= (nth 1 e) frame-t)
                  (= (nth 3 e) frame-b)
                  (> (nth 0 e) frame-l))
             (let ((sub-t (if (< (nth 1 (window-edges (car others)))
                                 (nth 1 (window-edges (cadr others))))
                              (car others) (cadr others)))
                   (sub-b (if (< (nth 1 (window-edges (car others)))
                                 (nth 1 (window-edges (cadr others))))
                              (cadr others) (car others))))
               (list :main-right w sub-t sub-b)))
            ;; main-top: (top / (left | right))
            ((and (= (nth 1 e) frame-t)
                  (= (nth 0 e) frame-l)
                  (= (nth 2 e) frame-r)
                  (< (nth 3 e) frame-b))
             (let ((sub-l (if (< (nth 0 (window-edges (car others)))
                                 (nth 0 (window-edges (cadr others))))
                              (car others) (cadr others)))
                   (sub-r (if (< (nth 0 (window-edges (car others)))
                                 (nth 0 (window-edges (cadr others))))
                              (cadr others) (car others))))
               (list :main-top w sub-l sub-r)))
            ;; main-bottom: ((left | right) / bottom)
            ((and (= (nth 3 e) frame-b)
                  (= (nth 0 e) frame-l)
                  (= (nth 2 e) frame-r)
                  (> (nth 1 e) frame-t))
             (let ((sub-l (if (< (nth 0 (window-edges (car others)))
                                 (nth 0 (window-edges (cadr others))))
                              (car others) (cadr others)))
                   (sub-r (if (< (nth 0 (window-edges (car others)))
                                 (nth 0 (window-edges (cadr others))))
                              (cadr others) (car others))))
               (list :main-bottom w sub-l sub-r))))))
       windows)))

  (defun rotate-windows--three-windows (direction &optional count)
    "Rotate a 3-window layout (1 main + 2 sub-windows) in DIRECTION.
(left | (top | bottom)) becomes (top | (left | right)) and so on.
Focus follows the active buffer to its new position."
    (let* ((windows (cl-remove-if 'window-dedicated-p (window-list)))
           (layout-info (rotate-windows--detect-3-window-layout windows)))
      (if (not layout-info)
          (message "Layout is not a 1-main + 2-sub window configuration")
        (let* ((layout-type (nth 0 layout-info))
               (w-main (nth 1 layout-info))
               (w-sub1 (nth 2 layout-info))
               (w-sub2 (nth 3 layout-info))
               (cur-win (selected-window))
               (s-main (window-state-get w-main))
               (s-sub1 (window-state-get w-sub1))
               (s-sub2 (window-state-get w-sub2))
               (cur-state (cond ((eq cur-win w-main) s-main)
                                ((eq cur-win w-sub1) s-sub1)
                                (t s-sub2)))
               (steps (pcase direction
                        (:clockwise (mod (or count 1) 4))
                        (:counter-clockwise (mod (- (or count 1)) 4)))))
          (if (= steps 0)
              (message "No rotation (count is multiple of 4)")
            (let ((curr-type layout-type)
                  (curr-main s-main)
                  (curr-s1 s-sub1)
                  (curr-s2 s-sub2))
              (dotimes (_ steps)
                (let ((old-s1 curr-s1)
                      (old-s2 curr-s2))
                  (pcase curr-type
                    (:main-left
                     (setq curr-type :main-top
                           curr-s1 old-s2
                           curr-s2 old-s1))
                    (:main-top
                     (setq curr-type :main-right
                           curr-s1 old-s1
                           curr-s2 old-s2))
                    (:main-right
                     (setq curr-type :main-bottom
                           curr-s1 old-s2
                           curr-s2 old-s1))
                    (:main-bottom
                     (setq curr-type :main-left
                           curr-s1 old-s1
                           curr-s2 old-s2)))))
              (delete-other-windows (car windows))
              (let (target-main target-s1 target-s2)
                (pcase curr-type
                  (:main-left
                   (setq target-main (selected-window))
                   (let ((w-sub (split-window-right)))
                     (select-window w-sub)
                     (setq target-s1 w-sub)
                     (setq target-s2 (split-window-below))))
                  (:main-top
                   (setq target-main (selected-window))
                   (let ((w-sub (split-window-below)))
                     (select-window w-sub)
                     (setq target-s1 w-sub)
                     (setq target-s2 (split-window-right))))
                  (:main-right
                   (let ((w-sub (selected-window))
                         (w-m (split-window-right)))
                     (setq target-main w-m)
                     (select-window w-sub)
                     (setq target-s1 w-sub)
                     (setq target-s2 (split-window-below))))
                  (:main-bottom
                   (let ((w-sub (selected-window))
                         (w-m (split-window-below)))
                     (setq target-main w-m)
                     (select-window w-sub)
                     (setq target-s1 w-sub)
                     (setq target-s2 (split-window-right)))))
                (window-state-put curr-main target-main)
                (window-state-put curr-s1 target-s1)
                (window-state-put curr-s2 target-s2)
                (let ((focus-win (cond ((eq cur-state curr-main) target-main)
                                       ((eq cur-state curr-s1) target-s1)
                                       (t target-s2))))
                  (select-window focus-win)))))))))

  (defun rotate-windows (direction &optional count)
    "Rotate non-dedicated windows in DIRECTION (:clockwise or :counter-clockwise).
COUNT specifies how many steps to rotate (default 1).
When 2 windows are present, horizontal split becomes vertical and vertical becomes horizontal.
When 3 windows form a 1-main + 2-sub layout, rotates the layout orientation:
  (left | (top | bottom)) becomes (top | (left | right)) and so on.
Cursor focus follows the active buffer to its new window position."
    (let* ((windows (rotate-windows--sort-clockwise
                     (cl-remove-if 'window-dedicated-p (window-list))))
           (n (length windows)))
      (cond
       ((< n 2)
        (message "Cannot rotate: need at least 2 windows"))
       ((= n 2)
        (rotate-windows--two-windows direction count))
       ((and (= n 3)
             (= (count-windows) 3)
             (rotate-windows--detect-3-window-layout windows))
        (rotate-windows--three-windows direction count))
       (t
        (let* ((step (pcase direction
                       (:clockwise (mod (or count 1) n))
                       (:counter-clockwise (mod (- (or count 1)) n))))
               (states (mapcar 'window-state-get windows))
               (cur-win (selected-window))
               (cur-idx (cl-position cur-win windows)))
          (if (= step 0)
              (message "No rotation (count is multiple of window count)")
            (dotimes (i n)
              (let ((target-win (nth (mod (+ i step) n) windows))
                    (state (nth i states)))
                (window-state-put state target-win)))
            ;; Follow active buffer to its new window position
            (if cur-idx
                (select-window (nth (mod (+ cur-idx step) n) windows))
              (when (window-live-p cur-win)
                (select-window cur-win)))))))))

  (defun rotate-windows-counter-clockwise (&optional count)
    "Rotate windows counter-clockwise (right-hand rule).
With prefix COUNT (e.g. `C-u 2' or `C-u 3'), shift COUNT times.
Cursor focus follows the active buffer to its new window position."
    (interactive "p")
    (rotate-windows :counter-clockwise (or count 1)))

  (defun rotate-windows-clockwise (&optional count)
    "Rotate windows clockwise (left-hand rule).
With prefix COUNT (e.g. `C-u 2' or `C-u 3'), shift COUNT times.
Cursor focus follows the active buffer to its new window position."
    (interactive "p")
    (rotate-windows :clockwise (or count 1)))

  ;; ======================================================================
  ;; ** ⌨️ Key Bindings & Shortcuts **
  ;; ======================================================================

  (with-eval-after-load 'key-chord
    (key-chord-define-global "hh" 'win-swap-horizontal)
    (key-chord-define-global "vv" 'win-swap-vertical)
    (key-chord-define-global "ww" 'toggle-window-split)
    (key-chord-define-global ",," 'rotate-windows-counter-clockwise) ; right-hand rule (CCW)
    (key-chord-define-global ",." 'rotate-windows-clockwise)         ; left-hand rule (CW)
    (key-chord-define-global "jj" 'avy-goto-char)   ; type the character rapidly
    (key-chord-define-global "jk" 'avy-goto-char-2) ; type the first 2 characters rapidly
    (key-chord-define-global "jl" 'avy-goto-line)
    (key-chord-define-global "jw" 'avy-goto-word-1) ; type 1st char for beginnings of words
    )
  (key-chord-mode 1)

  (global-set-key (kbd "C-c ,") 'rotate-windows-counter-clockwise)
  (global-set-key (kbd "C-c .") 'rotate-windows-clockwise)

  ;;; key-bindings I immediately miss
  (global-set-key (kbd "M-s s") 'helm-swoop)
  (global-set-key (kbd "C-x b") 'helm-mini)
  (global-set-key (kbd "M-y") 'helm-show-kill-ring)

  ;;; try these new ones
  (global-set-key (kbd "C-c f") 'select-frame-by-name)

  (global-set-key [kp-delete] 'delete-char) ;; sets fn-delete to be right-delete

  (global-set-key [(meta down)] 'scroll-other-window)    ; C-M-v
  (global-set-key [(meta up)] 'scroll-other-window-down) ; C-M-S-v

                                        ; was just f11, bad on Darwin
                                        ; similar to M-<f10> which is toggle-frame-maximized
  (global-set-key (kbd "M-<f11>") 'toggle-frame-fullscreen)

  (global-set-key [f5] 'global-whitespace-mode)
  (global-set-key [f6] 'toggle-truncate-lines)

  (global-set-key (kbd "C-c o") 'browse-url-at-point) ; like "o"pen

  (global-set-key (kbd "C-M-/") 'comint-dynamic-complete-filename)

  (define-key global-map (kbd "RET") 'newline-and-indent)

  ;; ======================================================================
  ;; ** 🔧 Mode-Specific Key Bindings **
  ;; ======================================================================

  (with-eval-after-load 'prog-mode
    ;; code folding
    ;; s- is super, aka Alt on darwin
    (define-key prog-mode-map (kbd "s-<double-mouse-1>") 'hs-toggle-hiding))

  (with-eval-after-load 'smerge-mode
    ;; M-s- is Meta+Super (Alt+Super on Linux, Command+Option on darwin).
    ;; Bound on smerge-mode-map so M-s-<up>/<down> only overrides global
    ;; adjust-date-on-line when smerge-mode is actually active in the buffer.
    (define-key smerge-mode-map (kbd "M-s-<up>") 'smerge-keep-upper)    ;; aka keep mine
    (define-key smerge-mode-map (kbd "M-s-<down>") 'smerge-keep-lower)) ;; aka keep other

  (with-eval-after-load 'magit
    ;; M-s- is Meta+Super (Alt+Super on Linux, Command+Option on darwin)
    (define-key magit-hunk-section-map (kbd "M-s-<up>") 'magit-smerge-keep-upper)    ;; aka keep mine
    (define-key magit-hunk-section-map (kbd "M-s-<down>") 'magit-smerge-keep-lower)) ;; aka keep other

  ;; ======================================================================
  ;; ** 📂 Project Management **
  ;; ======================================================================

  (with-eval-after-load 'projectile
    (setq projectile-enable-caching t)
    (setq projectile-tags-command "ctags -e -R ."))

  ;; ======================================================================
  ;; ** 🛠️ Utility Functions **
  ;; ======================================================================

  (defun insert-current-date () (interactive)
         (insert (shell-command-to-string "echo -n $(date +%Y-%m-%d)")))

  ;; Load date utilities
  (load-file (expand-file-name "lisp/date-utils.el" dotspacemacs-directory))

  (global-set-key (kbd "M-s-<up>") (lambda () (interactive) (adjust-date-on-line 1)))
  (global-set-key (kbd "M-s-<down>") (lambda () (interactive) (adjust-date-on-line -1)))

  (defun my-zap-to-char ()
    "Kill up to the ARG'th occurence of CHAR, and leave CHAR. If
     you are deleting forward, the CHAR is replaced and the point is
     put before CHAR"
    (insert char)
    (if (< 0 arg) (forward-char -1)))
  (advice-add 'zap-to-char :after #'my-zap-to-char)

  (defun md-bold-to-h3 ()
    "Convert a Markdown bold string (**text**) at point into a Markdown H3 heading."
    (interactive)
    (save-excursion
      ;; Go to beginning of line
      (beginning-of-line)
      ;; Check if line starts with "**"
      (when (looking-at "\\*\\*\\(.*?\\)\\*\\*")
        (let ((content (match-string 1)))
          (delete-region (point) (line-end-position))
          (insert (concat "### " content))))))

  ;; -- Load Dropbox Paper utilities --------------------------------------
  ;; Main benefits are:
  ;; M-s-<up>   (Meta+Super) change date later
  ;; M-s-<down> (Meta+Super) change date earlier
  (load-file (expand-file-name "lisp/dropbox-paper-utils.el" dotspacemacs-directory))

  (defun convert-dp-to-md ()
    "Clean up whitespace, collapse double newlines, and run dp-icon-convert-buffer-to-unicode."
    (interactive)
    (whitespace-cleanup)
    (save-excursion
      (goto-char (point-min))
      (replace-string
       (concat "\C-j\C-j")   ; two newlines
       "\C-j"                ; one newline
       nil))                 ; don’t ask for confirmation
    (dp-icon-convert-buffer-to-unicode))

  ;; ======================================================================
  ;; ** 📦 Package Configuration **
  ;; ======================================================================

  ;; Clears byte-obsolete-info for defadvice/destructuring-bind/callf on
  ;; emacs-startup-hook. lisp/ is already on load-path (see above).
  (require 'defadvice-patch-advanced)

  (with-eval-after-load 'company-statistics
    (defun company-statistics--save ()
      "Save statistics (Patched to include lexical-binding cookie)."
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert ";; -*- lexical-binding: t -*-\n")
        (let (print-level print-length)
          (encode-coding-string
           (format
            "%S"
            `(setq
              company-statistics--scores ,company-statistics--scores
              company-statistics--log ,company-statistics--log
              company-statistics--index ,company-statistics--index))
           'utf-8 nil (current-buffer))
          (let ((coding-system-for-write 'binary))
            (write-region nil nil company-statistics-file))))))

  ;; persp-mode's lighter throttle timer keeps a closed-over list of frames.
  ;; A frame deleted before the timer fires errors in `set-frame-parameter',
  ;; and because the list is only cleared on success it errors forever after:
  ;;   Error running timer: (wrong-type-argument frame-live-p #<dead frame ...>)
  ;; Short-lived emacsclient frames (server enabled 2026-09-23) trigger this.
  ;; Redefining the function here gives it fresh state and a dead-frame guard.
  (with-eval-after-load 'persp-mode
    (defun bds/persp-frame-lighter (frame)
      "Return the persp mode-line lighter string for FRAME."
      (let ((persp (cdr (persp-frame-window-persp-param-assq frame))))
        (if persp
            (format (propertize " #%.5s" 'face
                                (cond ((persp-nil-p persp) 'persp-face-lighter-nil-persp)
                                      ((persp-contain-buffer-p (current-buffer) persp)
                                       'persp-face-lighter-default)
                                      (t 'persp-face-lighter-buffer-not-in-persp)))
                    (persp-name persp))
          " #~")))

    (let (update-lighter-throttle-timer frames-to-update)
      (defun persp-update-frame-lighter (&optional f)
        "Schedule a throttled lighter update for frame F (patched: skips dead frames)."
        (unless f (setq f (selected-frame)))
        (when (persp-frame-good-p f)
          (cl-pushnew f frames-to-update)
          (if (timerp update-lighter-throttle-timer)
              (timer-set-time update-lighter-throttle-timer (time-add nil 1))
            (setq update-lighter-throttle-timer
                  (run-with-timer
                   1 nil
                   (lambda ()
                     (unwind-protect
                         (dolist (frame (cl-remove-if-not #'frame-live-p frames-to-update))
                           (set-frame-parameter frame 'persp-lighter
                                                (bds/persp-frame-lighter frame)))
                       (setq frames-to-update nil)
                       (force-mode-line-update)
                       (setq update-lighter-throttle-timer nil))))))))))

  ;; The eyebrowse segment only checks `eyebrowse-mode', then reads the
  ;; frame's eyebrowse slot and does (> slot 9) and (propertize tag ...).
  ;; posframe child frames (company, which-key) never run `eyebrowse-init'
  ;; because posframe binds `after-make-frame-functions' to nil, so their
  ;; slot is nil and redisplay logs:
  ;;   Error during redisplay: (eval (spaceline-ml-all-the-icons) t) signaled
  ;;   (wrong-type-argument number-or-marker-p nil)
  ;; Spaceline keeps a segment's :when on its toggle variable's plist and
  ;; inlines it at compile time, so tighten the guard and recompile if the
  ;; theme already exists (Spacemacs compiles it after user-config anyway).
  (with-eval-after-load 'spaceline-all-the-icons-segments
    (put 'spaceline-all-the-icons-eyebrowse-workspace-p :when
         '(and (bound-and-true-p eyebrowse-mode) (eyebrowse--get 'current-slot)))
    (when (fboundp 'spaceline-ml-all-the-icons)
      (spaceline-compile "all-the-icons")))

  ;; The git-status segment's diff-hl path predates diff-hl's 2025 rewrite:
  ;; it reduces over `diff-hl-changes' expecting (LINE LEN TYPE) hunks, but
  ;; that now returns ((:reference . X) (:working . X)) where X may even be an
  ;; async diff buffer, so the reducer does arithmetic on nil and redisplay logs
  ;; the same (wrong-type-argument number-or-marker-p nil) as above.  It also
  ;; ran `git diff' on every mode-line redraw.  Count diff-hl's own hunk
  ;; overlays instead: already computed, no subprocess, format-independent.
  (defun bds/diff-hl-line-stats ()
    "Return (ADDED REMOVED MODIFIED) line counts from diff-hl hunk overlays.
A deletion hunk has no lines left in the buffer, so it counts as 1."
    (save-restriction
      (widen)
      (cl-reduce
       (lambda (acc ovl)
         (let ((lines (max 1 (count-lines (overlay-start ovl) (overlay-end ovl)))))
           (pcase (overlay-get ovl 'diff-hl-hunk-type)
             ('insert (list (+ (nth 0 acc) lines) (nth 1 acc) (nth 2 acc)))
             ('delete (list (nth 0 acc) (1+ (nth 1 acc)) (nth 2 acc)))
             ('change (list (nth 0 acc) (nth 1 acc) (+ (nth 2 acc) lines)))
             (_ acc))))
       (seq-filter (lambda (ovl) (overlay-get ovl 'diff-hl-hunk))
                   (overlays-in (point-min) (point-max)))
       :initial-value '(0 0 0))))

  (defun bds/spaceline-git-statistics-advice (orig-fn)
    "Use `bds/diff-hl-line-stats' when diff-hl is the active gutter, else ORIG-FN."
    (if (and (bound-and-true-p diff-hl-mode)
             (not (bound-and-true-p git-gutter-mode))
             (not (bound-and-true-p git-gutter+-diffinfos)))
        (bds/diff-hl-line-stats)
      (funcall orig-fn)))

  (with-eval-after-load 'spaceline-all-the-icons-segments
    (advice-add 'spaceline-all-the-icons--git-statistics
                :around #'bds/spaceline-git-statistics-advice))

  ;; Markdown mode configuration
  (with-eval-after-load 'markdown-mode
    (define-key markdown-mode-map (kbd "C-c m t") #'markdown-toc-generate-toc)
    (define-key markdown-mode-map (kbd "C-c m r") #'markdown-toc-refresh-toc))

  (defun bds/markdown-defer-fontification ()
    "Defer font-lock in markdown buffers until typing pauses.
markdown-mode 2.8's `markdown-match-bold' rescans for enclosing code
spans at every bold candidate, which is slow in files with many
backticks (profiled 2026-12-04 on remindme/private/tower.md)."
    (setq-local jit-lock-defer-time 0.15))

  (add-hook 'markdown-mode-hook #'bds/markdown-defer-fontification)

  (use-package avy
    :ensure t)

  (use-package buffer-move
    :ensure t
    :bind (("<C-s-up>"    . buf-move-up) ; Control-super-up (matches EWM)
           ("<C-s-down>"  . buf-move-down)
           ("<M-s-left>"  . buf-move-left) ; Meta-super-left (C-s-left is ewm-frame-move-left)
           ("<M-s-right>" . buf-move-right)))

  (use-package expand-region
    :ensure t
    :bind ("C-=" . er/expand-region))

  (use-package multiple-cursors
    :ensure t
    :init
    :bind (;; spacemacs ("M-m s m r" . mc/edit-lines)
           ;; spacemacs ("M-m s m b" . mc/mark-all-like-this)
           ("C->"         . mc/mark-next-like-this)
           ("C-<"         . mc/mark-previous-like-this)
           ("C-!"         . mc/mark-next-symbol-like-this)
           ("s-r"         . mc/mark-all-in-region)
           ("s-m"         . mc/mark-all-dwim)))

  (use-package visual-regexp-steroids
    :ensure t
    :config
    (setq vr/engine 'pcre2el)  ; Use pcre2el for better regex support
    :bind (("M-%" . vr/replace)
           ("C-M-%" . vr/query-replace)))

  (use-package pcre2el
    :ensure t
    :config
    ;; Enable PCRE syntax in regex patterns
    (pcre-mode 1))

  (use-package helm-projectile
    :ensure t)

  ;; ======================================================================
  ;; ** ⚙️ Miscellaneous Settings **
  ;; ======================================================================

  ;; Suppress startup messages and warnings
  (setq inhibit-startup-message t)
  (setq inhibit-startup-echo-area-message t)

  ;; Reduce verbosity in messages buffer
  (setq message-log-max 1000)

  ;; Font-lock configuration for proper syntax highlighting
  (setq font-lock-verbose nil)
  (setq font-lock-support-mode 'jit-lock-mode)
  (setq font-lock-maximum-decoration t)
  (setq font-lock-global-modes '(not shell-mode))

  ;; Ensure font-lock is enabled
  (global-font-lock-mode t)

  ;; Ensure proper fontification for Emacs Lisp files
  (add-hook 'emacs-lisp-mode-hook
            (lambda ()
              (font-lock-mode t)
              (font-lock-ensure)))

  ;; Force fontification for current buffer if it's an Emacs Lisp file
  (when (and (buffer-file-name)
             (string-match "\\.el\\'" (buffer-file-name)))
    (font-lock-mode t)
    (font-lock-ensure))

  ;; Create a dummy 'quote' face to prevent warnings
  (defface quote nil
    "Dummy face to prevent 'Invalid face reference: quote' warnings."
    :group 'basic-faces)

  (setq make-backup-files t)

  (setq fill-column 99)

  ;;; Spacemacs need frame titles (helps with viewing multiple frames)
  (setq-default frame-title-format
                '((:eval (if (buffer-file-name)
                             (abbreviate-file-name (buffer-file-name))
                           "%b"))))

  ;; ======================================================================
  ;; ** 🏠 Location-Specific Configuration **
  ;; ======================================================================

  (setq locations '("home" "work"))
  (dolist (loc locations)
    (let ((init-file (concat "~/.spacemacs.d/" (concat loc "_init.el"))))
      (if (file-exists-p init-file)
          (progn
            (message (concat "loading " init-file))
            (load init-file)))))

  ;; ======================================================================
  ;; ** 🪟 EWM (Emacs Wayland Manager) & Pinentry **
  ;; ======================================================================

  ;; Start Emacs pinentry server when available so gpg-agent / ssh-add can
  ;; prompt in the minibuffer (especially under EWM where gnome-shell's
  ;; SystemPrompter is absent).
  ;; Disable `pinentry-popup-prompt-window': its `save-window-excursion' calls
  ;; `(quit-window)' on the *currently selected* window (not the *Pinentry*
  ;; split), which tries to bury/delete the active buffer and triggers
  ;; `(error "Selecting deleted buffer")'.
  (setq pinentry-popup-prompt-window nil)
  (when (fboundp 'pinentry-start)
    (ignore-errors (pinentry-start t)))

  (defun bds/gpg-warm-cache ()
    "Warm gpg-agent passphrase cache (signing + SSH) via Emacs pinentry."
    (interactive)
    (setq pinentry-popup-prompt-window nil)
    (when (fboundp 'pinentry-start)
      (ignore-errors (pinentry-start t)))
    (message "🔑 Warming GPG cache (enter passphrase in minibuffer if prompted)...")
    (let ((proc (start-process-shell-command
                 "gpg-warm-cache" nil
                 "INSIDE_EMACS=30.2 gpg --clearsign </dev/null >/dev/null 2>&1 && INSIDE_EMACS=30.2 ssh -T -o BatchMode=no -o ConnectTimeout=5 git@github.com >/dev/null 2>&1; exit 0")))
      (set-process-sentinel
       proc
       (lambda (_p _event)
         (let ((cached (string-match-p
                        " 1 "
                        (shell-command-to-string "gpg-connect-agent 'keyinfo --list' /bye 2>/dev/null"))))
           (if cached
               (message "✅ GPG/SSH key cache warmed (valid for 16h).")
             (message "⚠️ GPG cache still cold (passphrase cancelled or failed).")))))))

  (spacemacs/set-leader-keys "og" #'bds/gpg-warm-cache)

  (with-eval-after-load 'ewm
    ;; 1. Display scaling on Framework 13 (2880x1920 @ 120Hz -> 1.2x scale)
    (setopt ewm-output-config
            '(("eDP-1" :scale 1.2)))

    ;; 2. Intercept Spacemacs holy-mode leader (M-m) even when a Wayland
    ;;    surface has focus, alongside C-x, C-u, C-h, M-x.
    (setopt ewm-intercept-prefixes
            '(?\C-x ?\C-u ?\C-h ?\M-x ?\M-m
              (?\s-f :fullscreen)
              ("s-S-<left>" :fullscreen) ("s-S-<right>" :fullscreen)
              ("<MonBrightnessUp>" :fullscreen) ("<MonBrightnessDown>" :fullscreen)
              ("<AudioRaiseVolume>" :fullscreen) ("<AudioLowerVolume>" :fullscreen)
              ("<AudioMute>" :fullscreen) ("<AudioMicMute>" :fullscreen)
              ("<Print>" :fullscreen)))

    ;; 3. Hardware Brightness & Volume keys without requiring brightnessctl/wpctl:
    ;;    - Brightness uses elogind's SetBrightness D-Bus method (unprivileged)
    ;;    - Audio uses PulseAudio/PipeWire's pactl
    (defun bds/ewm-adjust-brightness (delta-pct)
      "Adjust amdgpu_bl0 backlight by DELTA-PCT percent via elogind D-Bus."
      (interactive "nDelta percent: ")
      (let* ((dir "/sys/class/backlight/amdgpu_bl0/")
             (read-num (lambda (f)
                         (string-to-number
                          (with-temp-buffer
                            (insert-file-contents (expand-file-name f dir))
                            (buffer-string)))))
             (cur (funcall read-num "brightness"))
             (max (funcall read-num "max_brightness"))
             (step (round (* max (/ (float delta-pct) 100.0))))
             (target (max 1 (min max (+ cur step))))
             (pct (round (* 100.0 (/ (float target) max)))))
        (start-process "ewm-brightness" nil
                       "busctl" "--system" "call"
                       "org.freedesktop.login1"
                       "/org/freedesktop/login1/session/auto"
                       "org.freedesktop.login1.Session"
                       "SetBrightness" "ssu"
                       "backlight" "amdgpu_bl0" (number-to-string target))
        (message "Brightness: %d%%" pct)))

    (define-key ewm-mode-map (kbd "<MonBrightnessUp>")
                (lambda () (interactive) (bds/ewm-adjust-brightness 5)))
    (define-key ewm-mode-map (kbd "<MonBrightnessDown>")
                (lambda () (interactive) (bds/ewm-adjust-brightness -5)))
    (define-key ewm-mode-map (kbd "<AudioRaiseVolume>")
                (ewm--cmd "pactl" "set-sink-volume" "@DEFAULT_SINK@" "+5%"))
    (define-key ewm-mode-map (kbd "<AudioLowerVolume>")
                (ewm--cmd "pactl" "set-sink-volume" "@DEFAULT_SINK@" "-5%"))
    (define-key ewm-mode-map (kbd "<AudioMute>")
                (ewm--cmd "pactl" "set-sink-mute" "@DEFAULT_SINK@" "toggle"))
    (define-key ewm-mode-map (kbd "<AudioMicMute>")
                (ewm--cmd "pactl" "set-source-mute" "@DEFAULT_SOURCE@" "toggle"))
    (when (bound-and-true-p ewm--module-mode)
      (ewm--send-intercept-keys)))

  ;; END
  )
(defun dotspacemacs/emacs-custom-settings ()
  "Emacs custom settings.
This is an auto-generated function, do not modify its content directly, use
Emacs customize menu instead.
This function is called at the very end of Spacemacs initialization."
  (custom-set-variables
   ;; custom-set-variables was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(epg-gpg-program "/usr/local/MacGPG2/bin/gpg2")
   '(package-selected-packages
     '(ace-link aggressive-indent anzu arduino-mode attrap auto-compile
                auto-highlight-symbol auto-minor-mode auto-yasnippet
                avy-jump-helm-line blacken browse-at-remote buffer-move
                centered-cursor-mode cider-eval-sexp-fu clean-aindent-mode
                clj-refactor clojure-snippets cmm-mode code-cells code-review
                color-identifiers-mode column-enforce-mode command-log-mode
                company-c-headers company-cabal company-emoji company-quickhelp
                company-statistics company-terraform company-web copilot
                cpp-auto-include csv-mode cython-mode dante dap-mode devdocs
                diff-hl diminish dired-quick-sort disable-mouse disaster docker
                dockerfile-mode dotenv-mode drag-stuff dumb-jump eat ebuild-mode
                edit-indirect elisp-def elisp-demos elisp-slime-nav ellama
                emmet-mode emoji-cheat-sheet-plus emr engine-mode esh-help
                eshell-prompt-extras eshell-z evil-anzu evil-args
                evil-cleverparens evil-escape evil-evilified-state evil-exchange
                evil-goggles evil-iedit-state evil-indent-plus evil-lion
                evil-lisp-state evil-matchit evil-mc evil-nerd-commenter
                evil-numbers evil-org evil-surround evil-textobj-line evil-tutor
                evil-unimpaired evil-visual-mark-mode evil-visualstar
                exec-path-from-shell expand-region eyebrowse fancy-battery
                flycheck-clj-kondo flycheck-elsa flycheck-haskell flycheck-package
                flycheck-pos-tip flyspell-correct-helm geiser gemini-mode gendoxy
                gh-md git-link git-messenger git-modes git-timemachine
                gitignore-templates gnuplot go-fill-struct go-gen-test go-mode
                godoctor golden-ratio google-c-style google-translate gptel
                graphql-mode haskell-snippets helm-ag helm-c-yasnippet helm-cider
                helm-comint helm-company helm-css-scss helm-descbinds
                helm-git-grep helm-hoogle helm-ls-git helm-lsp helm-make
                helm-mode-manager helm-org helm-org-rifle helm-projectile
                helm-purpose helm-pydoc helm-rg helm-themes helm-xref helpful
                hide-comnt highlight-indentation highlight-numbers
                highlight-parentheses hl-todo hlint-refactor holy-mode hoon-mode
                hungry-delete hybrid-mode impatient-mode indent-guide info+
                inspector js-doc js2-refactor json-mode json-navigator
                json-reformat jsonnet-mode key-chord keycast keychain-environment
                launchctl ligature link-hint live-py-mode livid-mode logcat
                lorem-ipsum lsp-haskell lsp-origami lsp-ui macrostep markdown-toc
                matlab-mode multi-line multi-term multi-vterm mwim nameless
                nodejs-repl npm-mode nyan-mode open-junk-file org-cliplink
                org-contrib org-download org-mime org-pomodoro org-present
                org-projectile org-rich-yank org-superstar orgit-forge
                osx-clipboard osx-dictionary osx-trash overseer page-break-lines
                paradox password-generator pcre2el pip-requirements pipenv pippel
                pkgbuild-mode poetry popwin prettier-js pug-mode py-isort pydoc
                pyenv-mode pylookup pytest qml-mode quickrun rainbow-delimiters
                rainbow-identifiers rainbow-mode restart-emacs
                reveal-in-osx-finder rg rjsx-mode ron-mode rustic sass-mode sayid
                scad-mode scss-mode shell-pop slim-mode smeargle sml-mode
                space-doc spaceline-all-the-icons spacemacs-purpose-popwin
                spacemacs-whitespace-cleanup sphinx-doc sql-indent stan-mode
                string-edit-at-point string-inflection symbol-overlay symon
                tagedit term-cursor terminal-here tern thrift toc-org toml-mode
                transient treemacs-icons-dired treemacs-magit treemacs-persp
                treemacs-projectile typescript-mode undo-fu undo-fu-session unfill
                unicode-fonts vala-mode vala-snippets valign vi-tilde-fringe
                visual-regexp visual-regexp-steroids volatile-highlights vundo
                web-beautify web-mode web-server websocket winum wolfram-mode
                writeroom-mode ws-butler yaml-mode yasnippet-snippets))
   '(safe-local-variable-directories '("/Users/durant/Repos/fctech/fctech-cpp-0001/")))
  (custom-set-faces
   ;; custom-set-faces was added by Custom.
   ;; If you edit it by hand, you could mess it up, so be careful.
   ;; Your init file should contain only one such instance.
   ;; If there is more than one, they won't work right.
   '(origami-fold-header-face ((t (:box (:line-width 1 :color "grey50"))))))
  )
