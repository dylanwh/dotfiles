;;; doom-selenized-light-theme.el --- Selenized light theme -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; Source: https://github.com/jan-warchol/selenized
;;
;;; Commentary:
;; Port of Jan Warchoł's Selenized Light color scheme for Doom Emacs.
;; Core colors use the canonical Selenized sRGB palette (variants.json col 0);
;; UI washes and intermediate neutrals are derived in CIELAB (L*a*b*) to
;; preserve Selenized's perceptual lightness and hue relationships.
;;; Code:

(require 'doom-themes)


;;
;;; Variables

(defgroup doom-selenized-light-theme nil
  "Options for the `doom-selenized-light' theme."
  :group 'doom-themes)

(defcustom doom-selenized-light-brighter-modeline nil
  "If non-nil, more vivid colors will be used to style the mode-line."
  :group 'doom-selenized-light-theme
  :type 'boolean)

(defcustom doom-selenized-light-brighter-comments nil
  "If non-nil, comments will be highlighted in more vivid colors."
  :group 'doom-selenized-light-theme
  :type 'boolean)

(defcustom doom-selenized-light-padded-modeline doom-themes-padded-modeline
  "If non-nil, adds a 4px padding to the mode-line.
Can be an integer to determine the exact padding."
  :group 'doom-selenized-light-theme
  :type '(choice integer boolean))


;;
;;; Theme definition

(def-doom-theme doom-selenized-light
  "A warm light theme inspired by Selenized Light."
  :family 'doom-selenized
  :background-mode 'light

  ;; name        default     256         16
  ((bg         '("#fbf3db" "#fbf3db" "brightwhite"  )) ; bg_0  L* 95.9
   (fg         '("#53676d" "#53676d" "black"        )) ; fg_0  L* 42.2

   (bg-alt     '("#ece3cc" "#ece3cc" "white"        )) ; bg_1  L* 90.4
   (fg-alt     '("#3a4d53" "#3a4d53" "black"        )) ; fg_1  L* 31.4

   (base0      '("#fffcf4" "#fffcf4" "brightwhite"  )) ; CIELAB L* 99.0
   (base1      '("#fbf3db" "#fbf3db" "brightwhite"  )) ; bg_0   L* 95.9
   (base2      '("#ece3cc" "#ece3cc" "white"        )) ; bg_1   L* 90.4
   (base3      '("#d5cdb6" "#d5cdb6" "white"        )) ; bg_2   L* 82.5
   (base4      '("#b2b3a5" "#b2b3a5" "brightblack"  )) ; CIELAB L* 72.5
   (base5      '("#909995" "#909995" "brightblack"  )) ; dim_0  L* 62.4
   (base6      '("#718081" "#718081" "brightblack"  )) ; CIELAB L* 52.4
   (base7      '("#53676d" "#53676d" "black"        )) ; fg_0   L* 42.2
   (base8      '("#3a4d53" "#3a4d53" "black"        )) ; fg_1   L* 31.4

   (grey       base5)
   (red        '("#d2212d" "#d2212d" "red"          ))
   (orange     '("#c25d1e" "#c25d1e" "brightred"    ))
   (green      '("#489100" "#489100" "green"        ))
   (teal       '("#00978a" "#00978a" "brightgreen"  )) ; br_cyan
   (yellow     '("#ad8900" "#ad8900" "yellow"       ))
   (blue       '("#0072d4" "#0072d4" "blue"         ))
   (dark-blue  '("#c9d1ef" "#c9d1ef" "brightblue"   )) ; CIELAB L* 84.1
   (magenta    '("#ca4898" "#ca4898" "magenta"      ))
   (violet     '("#8762c6" "#8762c6" "brightmagenta"))
   (cyan       '("#009c8f" "#009c8f" "cyan"         ))
   (dark-cyan  '("#b6dac5" "#b6dac5" "brightcyan"   )) ; CIELAB L* 84.0

   (br-red     '("#cc1729" "#cc1729" "brightred"    ))
   (br-green   '("#428b00" "#428b00" "brightgreen"  ))
   (br-yellow  '("#a78300" "#a78300" "brightyellow" ))
   (br-blue    '("#006dce" "#006dce" "brightblue"   ))
   (br-magenta '("#c44392" "#c44392" "brightmagenta"))
   (br-cyan    '("#00978a" "#00978a" "brightcyan"   ))
   (br-orange  '("#bc5819" "#bc5819" "brightred"    ))
   (br-violet  '("#825dc0" "#825dc0" "brightmagenta"))

   ;; CIELAB-derived UI background washes
   (diff-add-bg    '("#eaf1c3" "#eaf1c3" "white"        )) ; L* 93.6
   (diff-add-hl-bg '("#d8e8ae" "#d8e8ae" "brightgreen"  )) ; L* 89.6
   (diff-rem-bg    '("#ffe8dc" "#ffe8dc" "white"        )) ; L* 93.5
   (diff-rem-hl-bg '("#ffd9cb" "#ffd9cb" "brightred"    )) ; L* 89.5
   (diff-chg-bg    '("#ffe9d3" "#ffe9d3" "white"        )) ; L* 93.6
   (diff-chg-hl-bg '("#ffdabd" "#ffdabd" "brightyellow" )) ; L* 89.4
   (diff-hunk-bg   '("#efdfdf" "#efdfdf" "white"        )) ; L* 90.1
   (diff-hunk-hl   '("#ddc7da" "#ddc7da" "brightmagenta")) ; L* 82.5
   (isearch-bg     '("#fab585" "#fab585" "brightred"    )) ; L* 79.1
   (lazy-hl-bg     '("#f6dc9d" "#f6dc9d" "brightyellow" )) ; L* 88.6
   (deep-cyan      '("#007066" "#007066" "cyan"         )) ; L* 42.0

   ;; face categories -- required for all themes
   (highlight      blue)
   (vertical-bar   base3)
   (selection      base3)
   (builtin        br-magenta)
   (comments       (if doom-selenized-light-brighter-comments blue base5))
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
   (-modeline-bright doom-selenized-light-brighter-modeline)
   (-modeline-pad
    (when doom-selenized-light-padded-modeline
      (if (integerp doom-selenized-light-padded-modeline)
          doom-selenized-light-padded-modeline
        4)))

   (modeline-fg     fg-alt)
   (modeline-fg-alt base6)

   (modeline-bg
    (if -modeline-bright
        dark-blue
      base3))
   (modeline-bg-alt
    (if -modeline-bright
        (doom-darken dark-blue 0.05)
      (doom-darken bg-alt 0.06)))
   (modeline-bg-inactive     bg-alt)
   (modeline-bg-inactive-alt base3))


  ;;;; Base theme face overrides
  (((font-lock-comment-face &override)
    :slant 'italic
    :background (if doom-selenized-light-brighter-comments
                    (doom-blend blue bg 0.08)
                  'unspecified))
   ((line-number &override) :foreground base5)
   ((line-number-current-line &override) :foreground fg-alt :weight 'bold)
   (font-lock-negation-char-face        :foreground red    :weight 'bold)
   (font-lock-preprocessor-face         :foreground base6  :weight 'normal)
   (font-lock-preprocessor-char-face    :foreground base6  :weight 'normal)
   (font-lock-regexp-grouping-backslash :foreground yellow :weight 'bold)
   (font-lock-regexp-grouping-construct :foreground orange :weight 'bold)
   (isearch        :background isearch-bg :foreground fg-alt :weight 'bold)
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
   (header-line :background (if -modeline-bright base3 "#f3ebd3")
                :foreground (if -modeline-bright fg-alt fg)
                :box 'unspecified)
   (header-line-highlight :background dark-cyan :foreground fg-alt :weight 'bold)

   ;;;; agent-shell
   (agent-shell-model :foreground br-violet)
   (agent-shell-thought-level :foreground (if -modeline-bright fg-alt br-blue) :weight 'bold)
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
   (diff-refine-added   :foreground base0  :background br-green  :inverse-video nil :weight 'bold)
   (diff-refine-removed :foreground base0  :background br-red    :inverse-video nil :weight 'bold)
   (diff-refine-changed :foreground base0  :background br-orange :inverse-video nil :weight 'bold)
   (smerge-lower        :background diff-add-bg)
   (smerge-upper        :background diff-rem-bg)
   (smerge-base         :background diff-chg-bg)
   ;;;; doom-modeline
   (doom-modeline-bar :background highlight)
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
   (markdown-inline-code-face :foreground deep-cyan :background 'unspecified :weight 'normal)
   ;;;; org <built-in>
   (org-agenda-date-weekend :foreground violet :weight 'bold)
   (org-block            :background bg-alt :extend t)
   (org-block-background :background bg-alt)
   (org-block-begin-line :background bg-alt :foreground comments :extend t)
   (org-block-end-line   :background bg-alt :foreground comments :extend t)
   (org-code             :foreground deep-cyan :background 'unspecified :weight 'normal)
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

;;; doom-selenized-light-theme.el ends here
