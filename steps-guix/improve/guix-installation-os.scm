;; SPDX-License-Identifier: GPL-3.0-or-later

(use-modules (gnu)
             (gnu system install)
             (guix gexp))

(define channel-repository
  (local-file (assume-valid-file-name (getenv "GUIX_INSTALL_CHANNEL_REPO"))
              "local-guix-channel" #:recursive? #t))

(operating-system
  (inherit installation-os)
  (services
   (append
    (list (extra-special-file "/var/lib/guix/local-channels/guix"
                              channel-repository)
          (extra-special-file "/etc/guix/channels.scm"
                              (local-file "/root/.config/guix/channels.scm")))
    (operating-system-user-services installation-os))))
