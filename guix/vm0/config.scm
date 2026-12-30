(define-module (vm0 config)
  #:use-module (gnu))

(use-service-modules networking ssh)
(use-package-modules bootloaders ssh)

(operating-system
 (host-name "vm")
 (timezone "Etc/UTC")
 (bootloader (bootloader-configuration
              (bootloader grub-bootloader)
              ;; NOTE: `targets' is a list of device names.
              (targets '("/dev/vda"))
              (terminal-outputs '(console))))
 (file-systems (cons (file-system
                      (mount-point "/")
                      (device "/dev/vda1")
                      (type "ext4"))
                     %base-file-systems))
 (services
  (append (list
                ;; NOTE: dhcp-client-service-type was renamed to
                ;; dhcpcd-service-type upstream.
                (service dhcpcd-service-type)
                (service openssh-service-type
                         (openssh-configuration
                          (openssh openssh-sans-x)
                          (permit-root-login #t)
                          (authorized-keys
                           ;; Authorise our SSH key.
                           ;; NOTE: the key lives in ../files/, not ./files/.
                           `(("root" ,(local-file "../files/id_rsa.pub"))))
                          )))
          %base-services)))
