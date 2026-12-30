(define-module (home modules git)
  #:use-module (gnu home)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (gnu home services)
  #:use-module (home modules constants))

(define-public git-packages
  (list (specification->package "git")))

;; NOTE: upstream Guix removed the hyphenated (gnu home-services version-control)
;; module and its home-git-service-type; there is no replacement home service.
;; Git user/name/email is handled by the plain ~/.gitconfig, which the dotfiles
;; git role provisions, so no home service is needed.  `git-services' stays as
;; an empty list only because (home config) still references the binding.
(define-public git-services '())
