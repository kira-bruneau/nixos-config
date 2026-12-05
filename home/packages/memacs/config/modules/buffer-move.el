;; -*- lexical-binding: t; -*-

(use-package buffer-move
  ;; Vim-like + colemak layout
  :bind* (("C-M-S-h" . buf-move-left)
          ("C-M-S-n" . buf-move-down)
          ("C-M-S-e" . buf-move-up)
          ("C-M-S-i" . buf-move-right)))
