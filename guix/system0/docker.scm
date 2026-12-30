(define-module (system0 docker)
  #:use-module (guix gexp)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (gnu services docker))

(define-public docker-packages
  (map specification->package
       (list
        ;; a whale of container runtimes
        ;; https://www.docker.com/
        "docker"
        ;; CLI interface for the docker whale
        "docker-cli")))

(define-public docker-services
  (list
   ;; NOTE: current dockerd requires 'containerd, which is provided by
   ;; containerd-service-type, not by docker-service-type.  Without this the
   ;; system fails with "service 'dockerd' requires 'containerd', which is not
   ;; provided by any service".
   (service containerd-service-type)
   (service docker-service-type)))
