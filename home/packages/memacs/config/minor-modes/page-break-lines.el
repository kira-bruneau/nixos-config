;; -*- lexical-binding: t; -*-

(use-package page-break-lines :demand
  :hook consult-after-jump
  :config
  (global-page-break-lines-mode))
