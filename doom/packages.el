;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here, run 'doom sync' on
;; the command line, then restart Emacs for the changes to take effect.
;; Alternatively, use M-x doom/reload.


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
                                        ;(unpin! pinned-package)
;; ...or multiple packages
                                        ;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
                                        ;(unpin! t)


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
                                        ;(package! some-package)

;; To install a package directly from a particular repo, you'll need to specify
;; a `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
                                        ;(package! another-package
                                        ;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
                                        ;(package! this-package
                                        ;  :recipe (:host github :repo "username/repo"
                                        ;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, for whatever reason,
;; you can do so here with the `:disable' property:
                                        ;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
                                        ;(package! builtin-package :recipe (:nonrecursive t))
                                        ;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; nur package manager can't deal with; see raxod502/straight.el#279)
                                        ;(package! builtin-package :recipe (:branch "develop"))

(package! evil-ruby-text-objects)
(package! fish-mode)
(package! git-link)
(package! jenkinsfile-mode)
(package! age)
;;(package! gitignore-snippets)
(package! license-snippets)
(package! py-snippets)
(package! kdl-mode)
(package! jjdescription)
(package! vc-jj)
(package! shell-maker :pin "b28ee61a2533e408ed180662f83bb84fc8f84ba6")
(package! acp :pin "73940c8905b930b2386c1d2e355cf44c0feabfb2")

(package! agent-shell :pin "468ef219668a086eb19e374eb477106825734797")
(package! agent-shell-manager
  :recipe (:host github :repo "jethrokuan/agent-shell-manager"))
(package! orglink)
(package! shelldon)
;; (package! eglot-x
;;   :recipe (:host github :repo "dylanwh/eglot-x"))

;; If you only use Emacs in the terminal, your best bet is to disable the
;; solaire-mode package:
(package! solaire-mode :disable t)
(package! jq-ts-mode)
(package! pinentry)
(package! ssh-config-mode)
(package! qrencode)

;; Load local packages if file exists
(let ((local-packages (expand-file-name "local-packages.el" doom-user-dir)))
  (when (file-exists-p local-packages)
    (load local-packages)))
