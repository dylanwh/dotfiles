;;; doom-selenized-dark-theme.el --- Selenized dark theme -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; Source: https://github.com/jan-warchol/selenized
;;
;;; Commentary:
;; Port of Jan Warchoł's Selenized Dark color scheme for Doom Emacs.
;; Core colors use the canonical Selenized sRGB palette (variants.json col 0);
;; UI washes and intermediate neutrals are derived in CIELAB (L*a*b*) to
;; preserve Selenized's perceptual lightness and hue relationships.
;;; Code:

(require 'doom-themes)


;;
;;; Variables

(defgroup doom-selenized-dark-theme nil
  "Options for the `doom-selenized-dark' theme."
  :group 'doom-themes)

(defcustom doom-selenized-dark-brighter-modeline nil
  "If non-nil, more vivid colors will be used to style the mode-line."
  :group 'doom-selenized-dark-theme
  :type 'boolean)

(defcustom doom-selenized-dark-brighter-comments nil
  "If non-nil, comments will be highlighted in more vivid colors."
  :group 'doom-selenized-dark-theme
  :type 'boolean)

(defcustom doom-selenized-dark-padded-modeline doom-themes-padded-modeline
  "If non-nil, adds a 4px padding to the mode-line.
Can be an integer to determine the exact padding."
  :group 'doom-selenized-dark-theme
  :type '(choice integer boolean))


;;
;;; Theme definition

(def-doom-theme doom-selenized-dark
  "A dark ocean-teal theme inspired by Selenized Dark."
  :family 'doom-selenized
  :background-mode 'dark

  ;; name        default     256         16
  ((bg         '("#103c48" "#103c48" "black"        )) ; bg_0  L* 23.0
   (fg         '("#adbcbc" "#adbcbc" "white"        )) ; fg_0  L* 75.1

   (bg-alt     '("#184956" "#184956" "brightblack"  )) ; bg_1  L* 28.5
   (fg-alt     '("#cad8d9" "#cad8d9" "brightwhite"  )) ; fg_1  L* 85.3

   (base0      '("#0e2e37" "#0e2e37" "black"        )) ; CIELAB L* 17.1
   (base1      '("#103c48" "#103c48" "black"        )) ; bg_0   L* 23.0
   (base2      '("#184956" "#184956" "brightblack"  )) ; bg_1   L* 28.5
   (base3      '("#2d5b69" "#2d5b69" "brightblack"  )) ; bg_2   L* 36.1
   (base4      '("#51727c" "#51727c" "brightblack"  )) ; CIELAB L* 46.0
   (base5      '("#72898f" "#72898f" "brightblack"  )) ; dim_0  L* 55.5
   (base6      '("#8fa2a5" "#8fa2a5" "white"        )) ; CIELAB L* 65.3
   (base7      '("#adbcbc" "#adbcbc" "white"        )) ; fg_0   L* 75.1
   (base8      '("#cad8d9" "#cad8d9" "brightwhite"  )) ; fg_1   L* 85.3

   (grey       base5)
   (red        '("#fa5750" "#fa5750" "red"          ))
   (orange     '("#ed8649" "#ed8649" "brightred"    ))
   (green      '("#75b938" "#75b938" "green"        ))
   (teal       '("#53d6c7" "#53d6c7" "brightgreen"  )) ; br_cyan
   (yellow     '("#dbb32d" "#dbb32d" "yellow"       ))
   (blue       '("#4695f7" "#4695f7" "blue"         ))
   (dark-blue  '("#005790" "#005790" "blue"         )) ; CIELAB L* 35.7
   (magenta    '("#f275be" "#f275be" "magenta"      ))
   (violet     '("#af88eb" "#af88eb" "brightmagenta"))
   (cyan       '("#41c7b9" "#41c7b9" "cyan"         ))
   (dark-cyan  '("#005e5c" "#005e5c" "cyan"         )) ; CIELAB L* 35.6

   (br-red     '("#ff665c" "#ff665c" "brightred"    ))
   (br-green   '("#84c747" "#84c747" "brightgreen"  ))
   (br-yellow  '("#ebc13d" "#ebc13d" "brightyellow" ))
   (br-blue    '("#58a3ff" "#58a3ff" "brightblue"   ))
   (br-magenta '("#ff84cd" "#ff84cd" "brightmagenta"))
   (br-cyan    '("#53d6c7" "#53d6c7" "brightcyan"   ))
   (br-orange  '("#fd9456" "#fd9456" "brightred"    ))
   (br-violet  '("#bd96fa" "#bd96fa" "brightmagenta"))

   ;; CIELAB-derived UI background washes (pinned to bg_0/bg_1/bg_2 lightness)
   (diff-add-bg    '("#183f30" "#183f30" "black"      )) ; L* 23.5
   (diff-add-hl-bg '("#224b2f" "#224b2f" "green"      )) ; L* 28.3
   (diff-rem-bg    '("#443437" "#443437" "black"      )) ; L* 23.5
   (diff-rem-hl-bg '("#5d3a3a" "#5d3a3a" "red"        )) ; L* 28.5
   (diff-chg-bg    '("#3c3733" "#3c3733" "black"      )) ; L* 23.4
   (diff-chg-hl-bg '("#524034" "#524034" "yellow"     )) ; L* 28.7
   (diff-hunk-bg   '("#2d4560" "#2d4560" "brightblack")) ; L* 28.5
   (diff-hunk-hl   '("#48537b" "#48537b" "blue"       )) ; L* 36.0
   (lazy-hl-bg     '("#59552c" "#59552c" "yellow"     )) ; L* 35.6

   ;; face categories -- required for all themes
   (highlight      blue)
   (vertical-bar   base3)
   (selection      base3)
   (builtin        br-magenta)
   (comments       (if doom-selenized-dark-brighter-comments blue base5))
   (doc-comments   (doom-blend cyan base5 0.45))
   (constants      violet)
   (functions      magenta)
   (keywords       br-blue)
   (methods        magenta)
   (operators      fg-alt)
   (type           green)
   (strings        cyan)
   (variables      fg-alt)
   (numbers        orange)
   (region         base3)
   (error          red)
   (warning        yellow)
   (success        green)
   (vc-modified    orange)
   (vc-added       green)
   (vc-deleted     red)

   ;; custom categories
   (-modeline-bright doom-selenized-dark-brighter-modeline)
   (-modeline-pad
    (when doom-selenized-dark-padded-modeline
      (if (integerp doom-selenized-dark-padded-modeline)
          doom-selenized-dark-padded-modeline
        4)))

   (modeline-fg     fg-alt)
   (modeline-fg-alt base6)

   (modeline-bg
    (if -modeline-bright
        dark-blue
      base3))
   (modeline-bg-alt
    (if -modeline-bright
        (doom-darken dark-blue 0.12)
      (doom-darken base3 0.12)))
   (modeline-bg-inactive     bg-alt)
   (modeline-bg-inactive-alt base0))


  ;;;; Base theme face overrides
  (((font-lock-comment-face &override)
    :slant 'italic
    :background (if doom-selenized-dark-brighter-comments
                    (doom-blend blue bg 0.08)
                  'unspecified))
   ((line-number &override) :foreground base5)
   ((line-number-current-line &override) :foreground fg-alt :weight 'bold)
   (font-lock-negation-char-face        :foreground red    :weight 'bold)
   (font-lock-preprocessor-face         :foreground base6  :weight 'normal)
   (font-lock-preprocessor-char-face    :foreground base6  :weight 'normal)
   (font-lock-regexp-grouping-backslash :foreground yellow :weight 'bold)
   (font-lock-regexp-grouping-construct :foreground orange :weight 'bold)
   (isearch        :background br-orange  :foreground bg     :weight 'bold)
   (lazy-highlight :background lazy-hl-bg :foreground fg-alt :weight 'bold)
   (secondary-selection :background diff-hunk-bg :extend t)
   (show-paren-match    :foreground fg-alt :background dark-cyan :weight 'bold)
   (show-paren-mismatch :foreground base0  :background red       :weight 'bold)
   (completions-common-part      :foreground br-blue    :weight 'bold)
   (completions-first-difference :foreground br-magenta :weight 'bold)
   (dired-directory :foreground blue :weight 'bold)
   (mode-line
    :background modeline-bg :foreground modeline-fg
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg)))
   (mode-line-inactive
    :background modeline-bg-inactive :foreground modeline-fg-alt
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-inactive)))
   (mode-line-emphasis :foreground (if -modeline-bright base8 highlight))
   (header-line :background (if -modeline-bright base3 base0)
                :foreground (if -modeline-bright fg-alt fg)
                :box 'unspecified)
   (header-line-highlight :background dark-cyan :foreground fg-alt :weight 'bold)

   ;;;; agent-shell
   (agent-shell-model :foreground br-violet)
   (agent-shell-thought-level :foreground (if -modeline-bright br-cyan br-blue) :weight 'bold)
   (agent-shell-markdown-table-zebra
    :inherit 'agent-shell-markdown-table :background bg-alt :foreground 'unspecified :weight 'normal)
   ;;;; ansi-color / vterm (exact Selenized 16-color ANSI slots)
   (ansi-color-black          :foreground bg-alt     :background bg-alt)
   (ansi-color-white          :foreground base5      :background base5)
   (ansi-color-bright-black   :foreground base3      :background base3)
   (ansi-color-bright-red     :foreground br-red     :background br-red)
   (ansi-color-bright-green   :foreground br-green   :background br-green)
   (ansi-color-bright-yellow  :foreground br-yellow  :background br-yellow)
   (ansi-color-bright-blue    :foreground br-blue    :background br-blue)
   (ansi-color-bright-magenta :foreground br-magenta :background br-magenta)
   (ansi-color-bright-cyan    :foreground br-cyan    :background br-cyan)
   (ansi-color-bright-white   :foreground fg-alt     :background fg-alt)
   (vterm-color-black         :foreground bg-alt     :background base3)
   (vterm-color-red           :foreground red        :background br-red)
   (vterm-color-green         :foreground green      :background br-green)
   (vterm-color-yellow        :foreground yellow     :background br-yellow)
   (vterm-color-blue          :foreground blue       :background br-blue)
   (vterm-color-magenta       :foreground magenta    :background br-magenta)
   (vterm-color-cyan          :foreground cyan       :background br-cyan)
   (vterm-color-white         :foreground base5      :background fg-alt)
   ;;;; corfu / orderless
   (corfu-current :background region :foreground fg-alt)
   (corfu-border  :background base3)
   (corfu-bar     :background base5)
   (orderless-match-face-0 :foreground br-blue    :background 'unspecified :weight 'bold)
   (orderless-match-face-1 :foreground br-magenta :background 'unspecified :weight 'bold)
   (orderless-match-face-2 :foreground br-green   :background 'unspecified :weight 'bold)
   (orderless-match-face-3 :foreground br-yellow  :background 'unspecified :weight 'bold)
   ;;;; css-mode <built-in> / scss-mode
   (css-proprietary-property :foreground orange)
   (css-property             :foreground green)
   (css-selector             :foreground blue)
   ;;;; diff / smerge (CIELAB-balanced diff washes & crisp refine)
   (diff-added          :foreground green  :background diff-add-bg)
   (diff-removed        :foreground red    :background diff-rem-bg)
   (diff-changed        :foreground orange :background diff-chg-bg)
   (diff-refine-added   :foreground bg     :background br-green  :inverse-video nil :weight 'bold)
   (diff-refine-removed :foreground bg     :background br-red    :inverse-video nil :weight 'bold)
   (diff-refine-changed :foreground bg     :background br-orange :inverse-video nil :weight 'bold)
   (smerge-lower        :background diff-add-bg)
   (smerge-upper        :background diff-rem-bg)
   (smerge-base         :background diff-chg-bg)
   ;;;; doom-modeline
   (doom-modeline-bar :background (if -modeline-bright br-cyan highlight))
   (doom-modeline-buffer-file :inherit 'mode-line-buffer-id :weight 'bold)
   (doom-modeline-buffer-modified :foreground fg-alt :weight 'bold)
   (doom-modeline-buffer-path :inherit 'mode-line-emphasis :weight 'bold)
   (doom-modeline-buffer-project-root :foreground green :weight 'bold)
   (doom-modeline-evil-emacs-state  :foreground magenta)
   (doom-modeline-evil-insert-state :foreground br-blue)
   (doom-modeline-evil-normal-state :foreground br-green)
   (doom-modeline-evil-visual-state :foreground br-yellow)
   ;;;; magit (CIELAB-balanced diff washes)
   (magit-diff-added                  :foreground green     :background diff-add-bg    :extend t)
   (magit-diff-added-highlight        :foreground br-green  :background diff-add-hl-bg :weight 'bold :extend t)
   (magit-diff-removed                :foreground red       :background diff-rem-bg    :extend t)
   (magit-diff-removed-highlight      :foreground br-red    :background diff-rem-hl-bg :weight 'bold :extend t)
   (magit-diff-base                   :foreground orange    :background diff-chg-bg    :extend t)
   (magit-diff-base-highlight         :foreground br-orange :background diff-chg-hl-bg :weight 'bold :extend t)
   (magit-diff-context                :foreground base5     :background bg             :extend t)
   (magit-diff-context-highlight      :foreground fg        :background bg-alt         :extend t)
   (magit-diff-hunk-heading           :foreground fg        :background diff-hunk-bg   :extend t)
   (magit-diff-hunk-heading-highlight :foreground fg-alt    :background diff-hunk-hl   :weight 'bold :extend t)
   (magit-diff-file-heading-selection :foreground fg-alt    :background dark-blue      :weight 'bold :extend t)
   ;;;; markdown-mode
   (markdown-markup-face :foreground base5)
   (markdown-header-face :inherit 'bold :foreground br-blue)
   (markdown-url-face    :foreground cyan :weight 'normal)
   ((markdown-code-face &override) :background bg-alt)
   (markdown-inline-code-face :foreground cyan :background 'unspecified :weight 'normal)
   ;;;; org <built-in>
   (org-agenda-date-weekend :foreground violet :weight 'bold)
   (org-block            :background bg-alt :extend t)
   (org-block-background :background bg-alt)
   (org-block-begin-line :background bg-alt :foreground comments :extend t)
   (org-block-end-line   :background bg-alt :foreground comments :extend t)
   (org-code             :foreground cyan :background 'unspecified :weight 'normal)
   (org-link             :foreground blue :underline t)
   ;;;; outline <built-in>
   ((outline-1 &override) :foreground br-blue)
   ((outline-2 &override) :foreground br-green)
   ((outline-3 &override) :foreground br-yellow)
   ((outline-4 &override) :foreground br-cyan)
   ((outline-5 &override) :foreground br-orange)
   ((outline-6 &override) :foreground br-violet)
   ((outline-7 &override) :foreground br-magenta)
   ((outline-8 &override) :foreground br-red)
   ;;;; rainbow-delimiters
   (rainbow-delimiters-depth-1-face :foreground blue)
   (rainbow-delimiters-depth-2-face :foreground yellow)
   (rainbow-delimiters-depth-3-face :foreground cyan)
   (rainbow-delimiters-depth-4-face :foreground orange)
   (rainbow-delimiters-depth-5-face :foreground green)
   (rainbow-delimiters-depth-6-face :foreground violet)
   (rainbow-delimiters-depth-7-face :foreground magenta)
   ;;;; solaire-mode
   (solaire-mode-line-face
    :inherit 'mode-line
    :background modeline-bg-alt
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-alt)))
   (solaire-mode-line-inactive-face
    :inherit 'mode-line-inactive
    :background modeline-bg-inactive-alt
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-inactive-alt))))

  ;;;; Base theme variable overrides
  ())

;;; doom-selenized-dark-theme.el ends here
