(define-module (system0 autofs)
  #:use-module (gnu)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils))
(use-service-modules admin shepherd)
(use-package-modules linux nfs onc-rpc file-systems)

;; a stripped down version of autofs:
(define-public my-autofs
  (package
    (inherit autofs)
    (name "my-autofs")
    (arguments
     `(,@(substitute-keyword-arguments
             (package-arguments autofs)
           ((#:configure-flags cf)
            `(list "--enable-ignore-busy"
                   "--enable-sloppy-mount"
                   "--with-libtirpc")))))
    (inputs
     `(("e2fsprogs" ,e2fsprogs)
       ("libtirpc" ,libtirpc)
       ("nfs-utils" ,nfs-utils)
       ("util-linux" ,util-linux)))))

(define-public (automount-shepherd-service config)
  (list (shepherd-service
         (provision '(automount))
         (documentation "Run the automount server.")
         (requirement '(networking))
         (start #~(make-forkexec-constructor
                   (list #$(file-append my-autofs "/sbin/automount") "-f")
                   #:log-file "/var/log/automount.log"))
         (stop #~(make-kill-destructor)))))

(define-public automount-service-type
  (service-type
   (name 'automount)
   (description "Run the automount server.")
   (extensions
    (list (service-extension shepherd-root-service-type
                             automount-shepherd-service)
          ;; NOTE: rottlog-service-type was removed upstream; log rotation is
          ;; now provided by log-rotation-service-type.  Its `extend' appends
          ;; the extension's value to `external-log-files' (a list of strings),
          ;; so the extension must supply a list of file NAMES -- not a
          ;; log-rotation-configuration record (that raises "invalid value ...
          ;; for field 'external-log-files'").
          (service-extension log-rotation-service-type
                             (const (list "/var/log/automount.log")))
          (service-extension etc-service-type
                        (lambda (config)
                          `(
                            ("auto.media" ,(local-file "files/autofs/auto.media"))
                            ("auto.master" ,(local-file "files/autofs/auto.master")))))))
   (default-value '())))
