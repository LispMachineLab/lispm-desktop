;;; lispm-desktop-term-sums.eld --- The terminal modules LispM downloads  -*- lisp-data -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The SHA-256 of each library of the release term-module-VERSION, the
;; module lispm-desktop-term.el downloads for the sources in
;; native/lispm-desktop-term: a library whose SHA-256 is not the one here
;; is refused.  VERSION must be the version of those sources.
;; scripts/pin-term-module.py writes it (make pin) once the terminal
;; module workflow has published that release.

(:version "e10fb1c45efe84f9"
 :modules (("aarch64-apple-darwin" . "91b6a30f6c28e2d77fb310e2cd463422cad7e68c586db6629923a7546c58f2e6")
           ("aarch64-unknown-linux-gnu" . "77e750dc3a80923e0b0dff2dda09ef375876fe88c3938cf4e0212a77efddaf69")
           ("x86_64-unknown-linux-gnu" . "009ed969aab15c18ba7779956e7259ef4b3211e76d3e80e360029cc861090ebe")))
