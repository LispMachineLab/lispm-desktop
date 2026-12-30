;;; lispm-desktop-term-sums.eld --- The terminal modules LispM downloads  -*- lisp-data -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The SHA-256 of each library of the release term-module-VERSION, the
;; module lispm-desktop-term.el downloads for the sources in
;; native/lispm-desktop-term: a library whose SHA-256 is not the one here
;; is refused.  VERSION must be the version of those sources.
;; scripts/pin-term-module.py writes it (make pin) once the terminal
;; module workflow has published that release.

(:version "4f7592b224759897"
 :modules (("aarch64-apple-darwin" . "a41acee7e60a06118e5353ab27374b0be76deebf49dbe096778e051aebc96a25")
           ("aarch64-unknown-linux-gnu" . "de7340c9c1f452ee8097e8051d82051bb6484909c9bb39b34bbf02366b2eef35")
           ("x86_64-pc-windows-msvc" . "0db477d907d383fab8477bf27f1143fc05ad1ecc0cd4338922197bb4c7cae602")
           ("x86_64-unknown-linux-gnu" . "9b509f7d7456ad393215d39ecb1cf912f551f082a041a25bcef108030683cd5c")))
