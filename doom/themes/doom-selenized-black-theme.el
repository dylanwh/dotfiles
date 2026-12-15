;;; doom-selenized-black-theme.el --- Selenized black theme -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; Source: https://github.com/jan-warchol/selenized
;;
;;; Commentary:
;; Port of Jan Warchoł's Selenized Black color scheme for Doom Emacs.
;; Core colors use the canonical Selenized sRGB palette (variants.json col 0);
;; UI washes and intermediate neutrals are derived in CIELAB (L*a*b*) to
;; preserve Selenized's perceptual lightness and hue relationships.
;;; Code:

(require 'doom-themes)


;;
;;; Variables

(defgroup doom-selenized-black-theme nil
  "Options for the `doom-selenized-black' theme."
  :group 'doom-themes)

(defcustom doom-selenized-black-brighter-modeline nil
  "If non-nil, more vivid colors will be used to style the mode-line."
  :group 'doom-selenized-black-theme
  :type 'boolean)

(defcustom doom-selenized-black-brighter-comments nil
  "If non-nil, comments will be highlighted in more vivid colors."
  :group 'doom-selenized-black-theme
  :type 'boolean)

(defcustom doom-selenized-black-padded-modeline doom-themes-padded-modeline
  "If non-nil, adds a 4px padding to the mode-line.
Can be an integer to determine the exact padding."
  :group 'doom-selenized-black-theme
  :type '(choice integer boolean))


;;
;;; Theme definition

(def-doom-theme doom-selenized-black
  "A neutral dark theme inspired by Selenized Black."
  :family 'doom-selenized
  :background-mode 'dark

  ;; name        default     256         16
  ((bg         '("#181818" "#181818" "black"        )) ; bg_0  L*  8.2
   (fg         '("#b9b9b9" "#b9b9b9" "white"        )) ; fg_0  L* 75.1

   (bg-alt     '("#252525" "#252525" "brightblack"  )) ; bg_1  L* 14.7
   (fg-alt     '("#dedede" "#dedede" "brightwhite"  )) ; fg_1  L* 88.5

   (base0      '("#0b0b0b" "#0b0b0b" "black"        )) ; CIELAB L*  3.0
   (base1      '("#181818" "#181818" "black"        )) ; bg_0   L*  8.2
   (base2      '("#252525" "#252525" "brightblack"  )) ; bg_1   L* 14.7
   (base3      '("#3b3b3b" "#3b3b3b" "brightblack"  )) ; bg_2   L* 24.9
   (base4      '("#585858" "#585858" "brightblack"  )) ; CIELAB L* 37.4
   (base5      '("#777777" "#777777" "brightblack"  )) ; dim_0  L* 50.0
   (base6      '("#979797" "#979797" "white"        )) ; CIELAB L* 62.5
   (base7      '("#b9b9b9" "#b9b9b9" "white"        )) ; fg_0   L* 75.1
   (base8      '("#dedede" "#dedede" "brightwhite"  )) ; fg_1   L* 88.5

   (grey       base5)
   (red        '("#ed4a46" "#ed4a46" "red"          ))
   (orange     '("#e67f43" "#e67f43" "brightred"    ))
   (green      '("#70b433" "#70b433" "green"        ))
   (teal       '("#56d8c9" "#56d8c9" "brightgreen"  )) ; br_cyan
   (yellow     '("#dbb32d" "#dbb32d" "yellow"       ))
   (blue       '("#368aeb" "#368aeb" "blue"         ))
   (dark-blue  '("#0e457d" "#0e457d" "blue"         )) ; CIELAB L* 29.0
   (magenta    '("#eb6eb7" "#eb6eb7" "magenta"      ))
   (violet     '("#a580e2" "#a580e2" "brightmagenta"))
   (cyan       '("#3fc5b7" "#3fc5b7" "cyan"         ))
   (dark-cyan  '("#004e47" "#004e47" "cyan"         )) ; CIELAB L* 29.2

   (br-red     '("#ff5e56" "#ff5e56" "brightred"    ))
   (br-green   '("#83c746" "#83c746" "brightgreen"  ))
   (br-yellow  '("#efc541" "#efc541" "brightyellow" ))
   (br-blue    '("#4f9cfe" "#4f9cfe" "brightblue"   ))
   (br-magenta '("#ff81ca" "#ff81ca" "brightmagenta"))
   (br-cyan    '("#56d8c9" "#56d8c9" "brightcyan"   ))
   (br-orange  '("#fa9153" "#fa9153" "brightred"    ))
   (br-violet  '("#b891f5" "#b891f5" "brightmagenta"))

   ;; CIELAB-derived UI background washes
   (diff-add-bg    '("#172208" "#172208" "black"      )) ; L* 11.6
   (diff-add-hl-bg '("#1e300c" "#1e300c" "green"      )) ; L* 17.5
   (diff-rem-bg    '("#341612" "#341612" "black"      )) ; L* 11.6
   (diff-rem-hl-bg '("#4b1c19" "#4b1c19" "red"        )) ; L* 17.4
   (diff-chg-bg    '("#2e1a0d" "#2e1a0d" "black"      )) ; L* 11.6
   (diff-chg-hl-bg '("#412313" "#412313" "yellow"     )) ; L* 17.3
   (diff-hunk-bg   '("#2c2536" "#2c2536" "brightblack")) ; L* 16.1
   (diff-hunk-hl   '("#423655" "#423655" "blue"       )) ; L* 25.1
   (lazy-hl-bg     '("#534312" "#534312" "yellow"     )) ; L* 29.2

   ;; face categories -- required for all themes
   (highlight      blue)
   (vertical-bar   base3)
   (selection      base3)
   (builtin        br-magenta)
   (comments       (if doom-selenized-black-brighter-comments blue base5))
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
   (-modeline-bright doom-selenized-black-brighter-modeline)
   (-modeline-pad
    (when doom-selenized-black-padded-modeline
      (if (integerp doom-selenized-black-padded-modeline)
          doom-selenized-black-padded-modeline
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
    :background (if doom-selenized-black-brighter-comments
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

;;; doom-selenized-black-theme.el ends here
