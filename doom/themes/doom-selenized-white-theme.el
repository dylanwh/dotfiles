;;; doom-selenized-white-theme.el --- Selenized white theme -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; Source: https://github.com/jan-warchol/selenized
;;
;;; Commentary:
;; Port of Jan Warchoł's Selenized White color scheme for Doom Emacs.
;; Core colors use the canonical Selenized sRGB palette (variants.json col 0);
;; UI washes and intermediate neutrals are derived in CIELAB (L*a*b*) to
;; preserve Selenized's perceptual lightness and hue relationships.
;;; Code:

(require 'doom-themes)


;;
;;; Variables

(defgroup doom-selenized-white-theme nil
  "Options for the `doom-selenized-white' theme."
  :group 'doom-themes)

(defcustom doom-selenized-white-brighter-modeline nil
  "If non-nil, more vivid colors will be used to style the mode-line."
  :group 'doom-selenized-white-theme
  :type 'boolean)

(defcustom doom-selenized-white-brighter-comments nil
  "If non-nil, comments will be highlighted in more vivid colors."
  :group 'doom-selenized-white-theme
  :type 'boolean)

(defcustom doom-selenized-white-padded-modeline doom-themes-padded-modeline
  "If non-nil, adds a 4px padding to the mode-line.
Can be an integer to determine the exact padding."
  :group 'doom-selenized-white-theme
  :type '(choice integer boolean))


;;
;;; Theme definition

(def-doom-theme doom-selenized-white
  "A crisp neutral light theme inspired by Selenized White."
  :family 'doom-selenized
  :background-mode 'light

  ;; name        default     256         16
  ((bg         '("#ffffff" "#ffffff" "brightwhite"  )) ; bg_0  L* 100.0
   (fg         '("#474747" "#474747" "black"        )) ; fg_0  L*  30.2

   (bg-alt     '("#ebebeb" "#ebebeb" "white"        )) ; bg_1  L*  93.0
   (fg-alt     '("#282828" "#282828" "black"        )) ; fg_1  L*  16.1

   (base0      '("#ffffff" "#ffffff" "brightwhite"  )) ; bg_0   L* 100.0
   (base1      '("#f2f2f2" "#f2f2f2" "brightwhite"  )) ; CIELAB L*  95.5
   (base2      '("#ebebeb" "#ebebeb" "white"        )) ; bg_1   L*  93.0
   (base3      '("#cdcdcd" "#cdcdcd" "white"        )) ; bg_2   L*  82.4
   (base4      '("#a9a9a9" "#a9a9a9" "brightblack"  )) ; CIELAB L*  69.2
   (base5      '("#878787" "#878787" "brightblack"  )) ; dim_0  L*  56.3
   (base6      '("#666666" "#666666" "brightblack"  )) ; CIELAB L*  43.2
   (base7      '("#474747" "#474747" "black"        )) ; fg_0   L*  30.2
   (base8      '("#282828" "#282828" "black"        )) ; fg_1   L*  16.1

   (grey       base5)
   (red        '("#d6000c" "#d6000c" "red"          ))
   (orange     '("#d04a00" "#d04a00" "brightred"    ))
   (green      '("#1d9700" "#1d9700" "green"        ))
   (teal       '("#009a8a" "#009a8a" "brightgreen"  )) ; br_cyan
   (yellow     '("#c49700" "#c49700" "yellow"       ))
   (blue       '("#0064e4" "#0064e4" "blue"         ))
   (dark-blue  '("#c3d4ff" "#c3d4ff" "brightblue"   )) ; CIELAB L* 84.9
   (magenta    '("#dd0f9d" "#dd0f9d" "magenta"      ))
   (violet     '("#7f51d6" "#7f51d6" "brightmagenta"))
   (cyan       '("#00ad9c" "#00ad9c" "cyan"         ))
   (dark-cyan  '("#b5dcd5" "#b5dcd5" "brightcyan"   )) ; CIELAB L* 84.9

   (br-red     '("#bf0000" "#bf0000" "brightred"    ))
   (br-green   '("#008400" "#008400" "brightgreen"  ))
   (br-yellow  '("#af8500" "#af8500" "brightyellow" ))
   (br-blue    '("#0054cf" "#0054cf" "brightblue"   ))
   (br-magenta '("#c7008b" "#c7008b" "brightmagenta"))
   (br-cyan    '("#009a8a" "#009a8a" "brightcyan"   ))
   (br-orange  '("#ba3700" "#ba3700" "brightred"    ))
   (br-violet  '("#6b40c3" "#6b40c3" "brightmagenta"))

   ;; CIELAB-derived UI background washes
   (diff-add-bg    '("#e9fae1" "#e9fae1" "white"        )) ; L* 96.5
   (diff-add-hl-bg '("#d5f2c8" "#d5f2c8" "brightgreen"  )) ; L* 92.5
   (diff-rem-bg    '("#fff2ef" "#fff2ef" "white"        )) ; L* 96.4
   (diff-rem-hl-bg '("#ffe4dd" "#ffe4dd" "brightred"    )) ; L* 92.6
   (diff-chg-bg    '("#fff3ed" "#fff3ed" "white"        )) ; L* 96.6
   (diff-chg-hl-bg '("#ffe4d9" "#ffe4d9" "brightyellow" )) ; L* 92.5
   (diff-hunk-bg   '("#f1e5ff" "#f1e5ff" "white"        )) ; L* 92.6
   (diff-hunk-hl   '("#dbc7f4" "#dbc7f4" "brightmagenta")) ; L* 83.1
   (isearch-bg     '("#ffb28f" "#ffb28f" "brightred"    )) ; L* 79.1
   (lazy-hl-bg     '("#fee2ae" "#fee2ae" "brightyellow" )) ; L* 91.0
   (deep-cyan      '("#007064" "#007064" "cyan"         )) ; L* 42.0

   ;; face categories -- required for all themes
   (highlight      blue)
   (vertical-bar   base3)
   (selection      base3)
   (builtin        br-magenta)
   (comments       (if doom-selenized-white-brighter-comments blue base5))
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
   (-modeline-bright doom-selenized-white-brighter-modeline)
   (-modeline-pad
    (when doom-selenized-white-padded-modeline
      (if (integerp doom-selenized-white-padded-modeline)
          doom-selenized-white-padded-modeline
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
    :background (if doom-selenized-white-brighter-comments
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
   (header-line :background (if -modeline-bright base3 base1)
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

;;; doom-selenized-white-theme.el ends here
