;;; kanso-ink-theme.el --- Kansō Ink -*- lexical-binding: t; -*-
;; Tangled from config.org. Edit that file, not this one.

(require 'kanagawa-themes)

(deftheme kanso-ink "Kansō Ink: kanso.nvim's palette on kanagawa-themes' faces.")

(defconst kanso-ink-colors
  '(;; UI
    (fg "#C5C9C7") (fg-dim "#A4A7A4") (fg-reverse "#223249")
    (bg-dim "#1f1f26") (bg-gutter "#14171d")
    (bg-m3 "#14171d") (bg-m2 "#14171d") (bg-m1 "#14171d")
    (bg "#14171d") (bg-p1 "#1f1f26") (bg-p2 "#22262D")
    (special "#5C6066") (nontext "#5C6066") (whitespace "#4b4e57")
    (bg-visual "#393B44") (bg-search "#2D4F67")
    (pmenu-fg "#f2f1ef") (pmenu-fg-sel nil) (pmenu-bg "#14171d")
    (pmenu-bg-sel "#393B44") (pmenu-bg-sbar "#14171d") (pmenu-bg-thumb "#393B44")
    (float-fg "#A4A7A4") (float-bg "#14171d")
    (float-fg-border "#22262D") (float-bg-border "#14171d")
    ;; Syntax
    (syn-string "#8a9a7b") (syn-variable nil) (syn-number "#a292a3")
    (syn-constant "#b6927b") (syn-identifier "#8992a7") (syn-parameter "#909398")
    (syn-fun "#8ba4b0") (syn-statement "#8992a7") (syn-keyword "#8992a7")
    (syn-operator "#909398") (syn-preproc "#909398") (syn-type "#8ea4a2")
    (syn-regex "#c4746e") (syn-deprecated "#717C7C") (syn-comment "#75797f")
    (syn-punct "#909398") (syn-special-1 "#c4b28a")
    (syn-special-2 "#8992a7") (syn-special-3 "#8992a7")
    ;; VCS, diff, diagnostics
    (vcs-added "#76946A") (vcs-removed "#C34043") (vcs-changed "#DCA561")
    (diff-add "#2B3328") (diff-delete "#43242B")
    (diff-change "#252535") (diff-text "#49443C")
    (diag-ok "#98BB6C") (diag-error "#C34043") (diag-warning "#DCA561")
    (diag-info "#658594") (diag-hint "#6A9589")
    ;; Accents
    (black "#14171d") (red "#c4746e") (green "#8a9a7b") (yellow "#c4b28a")
    (blue "#8ba4b0") (magenta "#a292a3") (cyan "#8ea4a2") (white "#A4A7A4")
    (bright-black "#909398") (bright-red "#E46876") (bright-green "#87a987")
    (bright-yellow "#E6C384") (bright-blue "#7FB4CA") (bright-magenta "#938AA9")
    (bright-cyan "#7AA89F") (bright-white "#C5C9C7")
    (extend-color-1 "#b6927b") (extend-color-2 "#b98d7b"))
  "Kansō Ink palette. Overrides entries in `kanagawa-themes-wave-colors'.")

;; Bind Wave's colours, then Kansō's (later bindings win), and build the face
;; specs inside that scope at load time.
(apply #'custom-theme-set-faces 'kanso-ink
       (eval `(let ,(append kanagawa-themes-wave-colors kanso-ink-colors)
                (kanagawa-themes--face-specs))
             t))

(provide-theme 'kanso-ink)
