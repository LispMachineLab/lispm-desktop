;;; lispm-desktop-store-job.el --- Job for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'cl-lib)

(cl-defstruct (lispm-desktop-store-job (:constructor lispm-desktop-store--make-job)
                                       (:copier nil))
  "An install or an update the App Store was asked for."
  id item action group
  (state 'waiting) (stage 'waiting) (fraction 0.0)
  process log file before pending installed error stopped then
  ;; Actual starting commit of an update, independent of the catalog record.
  former
  ;; Resolved target reported before mutation, and pre-update bytecode paths.
  target bytecode
  ;; Bytes of pre-existing orphan bytecode if a child stops during rebuilding.
  orphan-bytecode
  ;; Non-nil when the child rejected preflight without changing the package.
  rejected
  ;; Original commit and bytecode inventory when repairing an existing package.
  repair repair-bytecode)

(provide 'lispm-desktop-store-job)
;;; lispm-desktop-store-job.el ends here
