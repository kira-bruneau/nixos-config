;; -*- lexical-binding: t; -*-

(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))
