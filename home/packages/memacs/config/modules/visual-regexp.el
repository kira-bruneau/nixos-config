;; -*- lexical-binding: t; -*-

(use-package visual-regexp
  :bind* (("C-c r" . vr/replace)
          ("C-c q" . vr/query-replace)
          ("C-c m" . vr/mc-mark)))
