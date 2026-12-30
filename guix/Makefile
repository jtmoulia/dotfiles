# Build the qcow2 VM image described by vm0/config.scm.
#
# NOTE: the previous rule referenced a non-existent `vm.scm'.  The only VM
# config in the tree is vm0/config.scm, and `guix system image' accepts that
# file positionally (it evaluates to an <operating-system>), so point at it.
#
# The result (vm0-image.qcow2) is a *read-only store GC root*: it is an
# immutable base image, not a writable disk.  For a running guest, create a
# qcow2 overlay backed by it (qemu-img create -f qcow2 -F qcow2 -b ...).
ALL: vm0-image.qcow2

vm0-image.qcow2: vm0/config.scm files/id_rsa.pub
	guix system image --image-type=qcow2 --load-path=. --root=$@ vm0/config.scm

.PHONY: ALL
