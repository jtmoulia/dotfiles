(define-module (home modules emacs)
  #:use-module (guix gexp)
  #:use-module (gnu home)
  #:use-module (gnu packages)
  #:use-module (gnu packages emacs)
  #:use-module (gnu packages emacs-xyz)
  #:use-module (gnu home services))

;; NOTE: upstream Guix removed the hyphenated modules that this file used to
;; pull in:
;;   (gnu home-services emacs)  -> the `home-emacs-service-type' no longer
;;                                 exists upstream (never landed).
;;   (gnu home-services-utils)  -> renamed to (gnu home services utils).
;;   (rde gexp)                 -> RDE extension; not needed for the packages.
;;
;; The emacs packages are still installed by the home profile (see
;; `emacs-packages', spliced into (home config)).  What is lost is only the old
;; `rebuild-elisp-packages? #t' behaviour, i.e. rebuilding each elisp package
;; against emacs-next-pgtk instead of using the prebuilt derivations.  There is
;; no in-core replacement for that; if per-package elisp rebuilding is needed
;; again it has to be done with package transformations.  NATIVE components
;; (notably emacs-vterm) may need to be verified against emacs-next-pgtk.

(define-public emacs-packages
  (append
   ;; explicitly use package from emacs-xyz
   (list emacs-guix)
   (map specification->package
       (list
        "emacs-next-pgtk"
        ;; for dtache emacs command detaching
        "dtach"
        "emacs-alert"
        "emacs-company"
        "emacs-dracula-theme"
        "emacs-evil"
        "emacs-hydra"
        "emacs-org"
        "emacs-org-edna"
        "emacs-org-modern"
        "emacs-org-pomodoro"
        ;; "emacs-org-ql"
        "emacs-org-super-agenda"
        "emacs-pdf-tools"
        "emacs-s"
        "emacs-tldr"
        "emacs-vertico"
        "emacs-vterm"))))

(define-public emacs-services '())
