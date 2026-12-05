;; -*- lexical-binding: t; -*-

(use-package windmove
  ;; Vim-like + colemak layout
  :bind* (("C-S-h" . windmove-left)
          ("C-S-n" . windmove-down)
          ("C-S-e" . windmove-up)
          ("C-S-i" . windmove-right)))
