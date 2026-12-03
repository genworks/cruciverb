;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/app.lisp -- Prompt Lab web-app seam for Cruciverb.
;;; Stateless puzzle generation with per-UTC-day daily caching and client localStorage state.

(in-package :cruciverb)

(defvar *cv-daily-cache* nil
  "Cached (date-str . bootstrap-json-string) for zero-latency initial page loads.")

(defun cv-bootstrap-json ()
  "Return today's cached bootstrap JSON containing Daily Themed, Daily Mini, and 12 themes."
  (let ((today (cv-utc-date-string)))
    (if (and *cv-daily-cache* (string= (car *cv-daily-cache*) today))
        (cdr *cv-daily-cache*)
        (let* ((dt (cv-generate-daily-themed today))
               (dm (cv-generate-daily-mini today))
               (json (cv-json-encode
                      (list :obj
                            "today" today
                            "dailyThemed" (cv-puzzle-to-json-obj dt)
                            "dailyMini" (cv-puzzle-to-json-obj dm)
                            "themes" (cv-themes-catalog-json)))))
          (setf *cv-daily-cache* (cons today json))
          json))))

(defun cv-handle-generate-request (raw-json)
  "Parse a client generation request JSON and return a fresh puzzle JSON string."
  (let* ((req (cv-json-decode raw-json))
         (mode (string-downcase (string (or (cv-jget req "mode") "themed"))))
         (theme (or (cv-jget req "theme") "lisp"))
         (size-raw (cv-jget req "size" 9))
         (size (cond ((integerp size-raw) size-raw)
                     ((stringp size-raw) (or (ignore-errors (parse-integer size-raw)) 9))
                     (t 9)))
         (seed-raw (cv-jget req "seed" 42))
         (seed (cond ((integerp seed-raw) (max 1 (abs seed-raw)))
                     ((stringp seed-raw) (max 1 (abs (or (ignore-errors (parse-integer seed-raw)) 42))))
                     (t 42)))
         (clues (if (string-equal (string (or (cv-jget req "clues") "standard")) "clever")
                    "clever" "standard"))
         (puz
           (cond
             ((string= mode "custom")
              (let* ((raw-words (cv-jget req "words"))
                     (pairs (loop for item in raw-words
                                  for w = (cv-jget item "word" "")
                                  for cl = (cv-jget item "clue" "")
                                  when (and (stringp w) (plusp (length w)))
                                    collect (cons w (if (stringp cl) cl "")))))
                (cv-generate-custom-puzzle pairs :size size :seed seed :clue-style clues)))
             ((string= mode "daily")
              ;; a share link names its day; a missing, malformed or future one is today
              (let ((date (cv-daily-date (cv-jget req "date"))))
                (if (<= size 5)
                    (cv-generate-daily-mini date)
                    (cv-generate-daily-themed date))))
             (t
              (cv-generate-themed-puzzle :theme-id theme :size size :seed seed
                                         :clue-style clues :mode "themed")))))
    (cv-puzzle-to-json puz)))

(define-object app (datastar-mixin prompt-lab:web-app)
  :input-slots
  ((title "Cruciverb — Themed Crossword Puzzles")
   (objects nil))
  :computed-slots
  ((use-x-ite? nil)
   (use-x3dom? nil)
   (use-svgpanzoom? nil)
   (additional-header-content
    (let* ((base (or (call-next-method) ""))
           (needle "<link href=\"/prompt-lab/app-static/demo/css/demos-style.css\" rel=\"stylesheet\" type=\"text/css\" />")
           (pos (search needle base))
           (clean (if pos
                      (concatenate 'string (subseq base 0 pos) (subseq base (+ pos (length needle))))
                      base)))
      (string-append clean
                     (the datastar-head-content)
                     "<style>#demo-busy-overlay{display:none !important}</style>")))
   (payload-seq 0 :settable)
   (payload-json "" :settable)
   (payload-html
    (with-lhtml-string ()
      (:span :id "cv-server-payload"
             :style "display:none"
             :data-seq (format nil "~d" (the payload-seq))
             (str (cv-html-esc (the payload-json))))))
   (body
    (with-lhtml-string ()
      (:div :id "cv-root" :class "cv-app" :data-skin "light"
            :data-init (the datastar-stream-attribute)
        (:style (str *cv-css*))
        ;; Masthead & Controls
        (:header :class "cv-masthead"
          (:div :class "cv-masthead-inner"
            (:div :class "cv-brand"
              (:h1 :class "cv-wordmark" "Cruciverb")
              (:span :id "cv-masthead-date" :class "cv-date-pill" "Daily Edition"))
            (:div :class "cv-toolbar"
              ;; Timer & Gold Star eligibility
              (:div :class "cv-timer-box" :title "Solve timer (Gold Star earned without Reveal or Autocheck)"
                (:span :id "cv-gold-star" :class "cv-star-badge" "★")
                (:span :id "cv-timer-val" "0:00")
                (:button :type "button" :id "cv-pause-btn" :class "cv-btn cv-btn-icon"
                         :style "border:none;padding:2px 4px;background:transparent"
                         :title "Pause or resume timer" "⏸"))
              ;; Pencil toggle
              (:button :type "button" :id "cv-pencil-btn" :class "cv-btn" :title "Toggle Pencil Mode" "✎ Pencil")
              ;; Check dropdown
              (:div :class "cv-menu-wrap"
                (:button :type "button" :id "cv-check-btn" :class "cv-btn" "Check ▾")
                (:div :id "cv-check-menu" :class "cv-menu-pop"
                  (:button :type "button" :id "cv-chk-sq" :class "cv-menu-item" "Check Square")
                  (:button :type "button" :id "cv-chk-wd" :class "cv-menu-item" "Check Word")
                  (:button :type "button" :id "cv-chk-all" :class "cv-menu-item" "Check Puzzle")
                  (:div :class "cv-menu-sep")
                  (:button :type "button" :id "cv-chk-auto" :class "cv-menu-item"
                    (:span "Autocheck")
                    (:strong :id "cv-auto-mark" "OFF"))))
              ;; Reveal dropdown
              (:div :class "cv-menu-wrap"
                (:button :type "button" :id "cv-reveal-btn" :class "cv-btn" "Reveal ▾")
                (:div :id "cv-reveal-menu" :class "cv-menu-pop"
                  (:button :type "button" :id "cv-rev-sq" :class "cv-menu-item" "Reveal Square")
                  (:button :type "button" :id "cv-rev-wd" :class "cv-menu-item" "Reveal Word")
                  (:button :type "button" :id "cv-rev-all" :class "cv-menu-item" "Reveal Puzzle")))
              ;; Clear dropdown
              (:div :class "cv-menu-wrap cv-hide-sm"
                (:button :type "button" :id "cv-clear-btn" :class "cv-btn" "Clear ▾")
                (:div :id "cv-clear-menu" :class "cv-menu-pop"
                  (:button :type "button" :id "cv-clr-wd" :class "cv-menu-item" "Clear Word")
                  (:button :type "button" :id "cv-clr-all" :class "cv-menu-item" "Clear Puzzle")))
              ;; Puzzles / Generator button
              (:button :type "button" :id "cv-puzzles-btn" :class "cv-btn cv-btn-primary" "✦ Puzzles")
              ;; 3-way Skin Switcher
              (:div :class "cv-skin-seg" :role "group" :aria-label "Color theme"
                (:button :type "button" :class "cv-skin-btn cv-on" :data-skin "light" "Light")
                (:button :type "button" :class "cv-skin-btn" :data-skin "sepia" "Sepia")
                (:button :type "button" :class "cv-skin-btn" :data-skin "dark" "Dark"))
              ;; Tools / More menu
              (:div :class "cv-menu-wrap"
                (:button :type "button" :id "cv-more-btn" :class "cv-btn cv-btn-icon" :title "Export, Print, Share, Sound" "⋯")
                (:div :id "cv-more-menu" :class "cv-menu-pop"
                  (:button :type "button" :id "cv-tool-ipuz" :class "cv-menu-item" "Download .ipuz")
                  (:button :type "button" :id "cv-tool-print" :class "cv-menu-item" "Print Sheet")
                  (:button :type "button" :id "cv-tool-share" :class "cv-menu-item" "Copy Share Link")
                  (:div :class "cv-menu-sep")
                  (:button :type "button" :id "cv-tool-mute" :class "cv-menu-item"
                    (:span "Chime Sound")
                    (:strong :id "cv-mute-mark" "ON"))
                  (:button :type "button" :id "cv-tool-clues" :class "cv-menu-item" "Toggle Clue Lists"))))))

        ;; Main Editorial Workspace
        (:main :class "cv-main"
          (:div :class "cv-puz-header"
            (:div :class "cv-puz-title-wrap"
              (:h2 :id "cv-puz-title" :class "cv-puz-title" "Daily Themed Crossword")
              (:p :id "cv-puz-sub" :class "cv-puz-sub" "Starred theme entries and crisp interlocking fill"))
            (:div :class "cv-puz-meta"
              (:span :id "cv-size-chip" :class "cv-chip" "Midi 9×9")
              (:span :id "cv-seed-chip" :class "cv-chip" "Daily")
              (:span :id "cv-clues-chip" :class "cv-chip cv-hide-sm" "Standard Clues")
              (:div :class "cv-progress-wrap"
                (:div :class "cv-progress-bar" (:div :id "cv-progress-fill" :class "cv-progress-fill"))
                (:span :id "cv-progress-txt" "0/0"))))

          ;; Notice Banner (custom theme feedback, etc.)
          (:div :id "cv-notice" :class "cv-notice"
            (:span :id "cv-notice-text" "")
            (:button :type "button" :id "cv-notice-close" :class "cv-btn cv-btn-icon" "×"))

          ;; 2-Column Editorial Board + Clues
          (:div :class "cv-workspace"
            (:section :class "cv-board-col"
              ;; Active Clue Banner
              (:div :class "cv-clue-banner"
                (:button :type "button" :id "cv-prev-clue" :class "cv-clue-nav-btn" :aria-label "Previous clue" "‹")
                (:div :id "cv-banner-body" :class "cv-clue-banner-body" :title "Click or press Space to toggle Across / Down"
                  (:span :id "cv-banner-num" :class "cv-clue-banner-num" "1A")
                  (:span :id "cv-banner-text" :class "cv-clue-banner-text" "Loading puzzle…"))
                (:button :type "button" :id "cv-next-clue" :class "cv-clue-nav-btn" :aria-label "Next clue" "›"))
              ;; Square Crossword Grid + Pause Curtain
              (:div :class "cv-grid-frame"
                (:div :id "cv-grid" :class "cv-grid" :role "grid" :aria-label "Crossword puzzle grid")
                (:div :id "cv-pause-overlay" :class "cv-pause-overlay"
                  (:h3 "Game Paused")
                  (:p :style "margin:0;font-size:14px;opacity:.9" "Your timer is paused and the grid is veiled.")
                  (:button :type "button" :id "cv-resume-btn" :class "cv-btn cv-btn-primary" "Resume Puzzle"))))

            ;; Dual Across / Down Clue Lists
            (:section :id "cv-clues-col" :class "cv-clues-col"
              (:div :class "cv-clue-pane"
                (:div :class "cv-clue-pane-head" "Across")
                (:ul :id "cv-across-list" :class "cv-clue-list"))
              (:div :class "cv-clue-pane"
                (:div :class "cv-clue-pane-head" "Down")
                (:ul :id "cv-down-list" :class "cv-clue-list")))))

        ;; Custom Mobile Touch QWERTY Keyboard
        (:div :id "cv-mobile-kbd" :class "cv-mobile-kbd" :aria-label "On-screen keyboard"
          (:div :class "cv-kbd-row"
            (dolist (k '("Q" "W" "E" "R" "T" "Y" "U" "I" "O" "P"))
              (htm (:button :type "button" :class "cv-kbd-key" :data-key k (str k)))))
          (:div :class "cv-kbd-row"
            (dolist (k '("A" "S" "D" "F" "G" "H" "J" "K" "L"))
              (htm (:button :type "button" :class "cv-kbd-key" :data-key k (str k)))))
          (:div :class "cv-kbd-row"
            (:button :type "button" :id "cv-kbd-pencil" :class "cv-kbd-key cv-kbd-wide" :data-key "PENCIL" :title "Pencil Mode" "✎")
            (dolist (k '("Z" "X" "C" "V" "B" "N" "M"))
              (htm (:button :type "button" :class "cv-kbd-key" :data-key k (str k))))
            (:button :type "button" :class "cv-kbd-key cv-kbd-wide" :data-key "BACK" :aria-label "Backspace" "⌫")))

        ;; Puzzle Picker & Custom Theme Generator Modal
        (:div :id "cv-gen-modal" :class "cv-modal-bg" :role "dialog" :aria-modal "true" :aria-label "Choose or generate a crossword"
          (:div :class "cv-modal"
            (:div :class "cv-modal-head"
              (:h2 "Puzzles & Theme Generator")
              (:button :type "button" :id "cv-gen-close" :class "cv-btn cv-btn-icon" "×"))
            (:div :class "cv-modal-body"
              (:div :class "cv-tabs"
                (:button :type "button" :class "cv-tab cv-on" :data-tab "cv-tab-daily" "Daily Puzzles")
                (:button :type "button" :class "cv-tab" :data-tab "cv-tab-themes" "12 Theme Packs")
                (:button :type "button" :class "cv-tab" :data-tab "cv-tab-custom" "Custom Theme Builder"))

              ;; Tab 1: Daily Puzzles
              (:div :id "cv-tab-daily" :class "cv-tab-panel cv-on"
                (:p :style "margin:0 0 12px;font-size:13.5px;color:var(--cv-muted)"
                    "Fresh deterministic crosswords every day at 00:00 UTC — every visitor solves the exact same daily grids.")
                (:div :class "cv-daily-grid"
                  (:button :type "button" :id "cv-pick-daily-mini" :class "cv-pick-card"
                    (:span :class "cv-chip" :style "align-self:flex-start" "Mini 5×5 · ~1 min")
                    (:div :class "cv-pick-card-title" "Today's Daily Mini")
                    (:div :class "cv-pick-card-sub" "Crisp five-by-five speed crossword for a quick coffee break."))
                  (:button :type "button" :id "cv-pick-daily-themed" :class "cv-pick-card"
                    (:span :class "cv-chip" :style "align-self:flex-start" "Midi 9×9 · ~5 min")
                    (:div :class "cv-pick-card-title" "Today's Daily Themed")
                    (:div :class "cv-pick-card-sub" "180° rotationally symmetric themed puzzle with starred entries and shaded squares."))))

              ;; Tab 2: 12 Theme Packs
              (:div :id "cv-tab-themes" :class "cv-tab-panel"
                (:div :id "cv-theme-grid" :class "cv-theme-grid")
                (:div :class "cv-form-row"
                  (:div
                    (:label :class "cv-label" :for "cv-gen-size" "Grid Size")
                    (:select :id "cv-gen-size" :class "cv-select"
                      (:option :value "5" "Mini (5×5)")
                      (:option :value "9" :selected "selected" "Midi (9×9 Symmetric)")
                      (:option :value "11" "Classic (11×11 Symmetric)")))
                  (:div
                    (:label :class "cv-label" :for "cv-gen-clues" "Clue Style")
                    (:select :id "cv-gen-clues" :class "cv-select"
                      (:option :value "standard" :selected "selected" "Standard (Mon–Wed)")
                      (:option :value "clever" "Clever (Thu–Sat)")))
                  (:div
                    (:label :class "cv-label" :for "cv-gen-seed" "Seed (Optional)")
                    (:input :type "number" :id "cv-gen-seed" :class "cv-input" :placeholder "Random" :style "width:120px")))
                (:button :type "button" :id "cv-gen-submit" :class "cv-btn cv-btn-primary" "Generate Puzzle"))

              ;; Tab 3: Custom Theme Builder
              (:div :id "cv-tab-custom" :class "cv-tab-panel"
                (:p :style "margin:0 0 12px;font-size:13.5px;color:var(--cv-muted)"
                    "Enter 1 to 3 custom theme words (3–11 letters, A–Z) and optional clues. Our Common Lisp constraint solver weaves them directly into a live solvable crossword.")
                (:div :class "cv-custom-row"
                  (:input :type "text" :id "cv-cw-1" :class "cv-input" :placeholder "Word 1 (e.g. DETROIT)" :maxlength "11")
                  (:input :type "text" :id "cv-cc-1" :class "cv-input" :placeholder "Optional clue for Word 1" :maxlength "110"))
                (:div :class "cv-custom-row"
                  (:input :type "text" :id "cv-cw-2" :class "cv-input" :placeholder "Word 2 (e.g. HURON)" :maxlength "11")
                  (:input :type "text" :id "cv-cc-2" :class "cv-input" :placeholder "Optional clue for Word 2" :maxlength "110"))
                (:div :class "cv-custom-row"
                  (:input :type "text" :id "cv-cw-3" :class "cv-input" :placeholder "Word 3 (optional)" :maxlength "11")
                  (:input :type "text" :id "cv-cc-3" :class "cv-input" :placeholder "Optional clue for Word 3" :maxlength "110"))
                (:div :class "cv-form-row" :style "margin-top:10px"
                  (:div
                    (:label :class "cv-label" :for "cv-custom-size" "Preferred Grid Size")
                    (:select :id "cv-custom-size" :class "cv-select"
                      (:option :value "5" "Mini (5×5, words ≤ 5)")
                      (:option :value "9" :selected "selected" "Midi (9×9, words ≤ 9)")
                      (:option :value "11" "Classic (11×11, words ≤ 11)"))))
                (:button :type "button" :id "cv-custom-submit" :class "cv-btn cv-btn-primary" "Weave Custom Crossword")))))

        ;; Solved Celebration Modal
        (:div :id "cv-solved-modal" :class "cv-modal-bg" :role "dialog" :aria-modal "true" :aria-label "Puzzle Solved"
          (:div :class "cv-modal cv-modal-sm"
            (:div :class "cv-modal-head"
              (:h2 :id "cv-solved-heading" "Gold Star Solve!")
              (:button :type "button" :id "cv-solved-close" :class "cv-btn cv-btn-icon" "×"))
            (:div :class "cv-modal-body"
              (:div :class "cv-solved-hero"
                (:div :id "cv-solved-star" :class "cv-solved-star" "★")
                (:div :id "cv-solved-time" :class "cv-solved-time" "0:00")
                (:div :id "cv-solved-sub" :style "font-size:13.5px;color:var(--cv-muted)" ""))
              (:div :class "cv-stats-strip"
                (:div :class "cv-stat-box"
                  (:div :id "cv-stat-solved" :class "cv-stat-val" "0")
                  (:div :class "cv-stat-lbl" "Solved"))
                (:div :class "cv-stat-box"
                  (:div :id "cv-stat-gold" :class "cv-stat-val" "0")
                  (:div :class "cv-stat-lbl" "Gold Stars"))
                (:div :class "cv-stat-box"
                  (:div :id "cv-stat-streak" :class "cv-stat-val" "0")
                  (:div :class "cv-stat-lbl" "Daily Streak")))
              (:div :style "display:flex;flex-wrap:wrap;gap:8px;justify-content:center"
                (:button :type "button" :id "cv-solved-share" :class "cv-btn cv-btn-primary" "Copy Result Card")
                (:button :type "button" :id "cv-solved-ipuz" :class "cv-btn" "Download .ipuz")
                (:button :type "button" :id "cv-solved-another" :class "cv-btn" "Play Another")))))

        ;; Toast Notification
        (:div :id "cv-toast" :class "cv-toast" :role "status" :aria-live "polite" "")

        ;; Editorial Colophon Footer
        (:footer :class "cv-footer"
          "Built in Common Lisp with "
          (:a :href "https://genworks.com/" :target "_blank" :rel "noopener" "Gendl")
          " · Part of "
          (:a :href "https://genworks.com/games-room/" :target "_blank" :rel "noopener" "The Games Room")
          " · Free, open source, no ads")

        ;; Hidden Bootstrap JSON & Server Generation Transport
        (:script :id "cv-bootstrap" :type "application/json" (str (cv-bootstrap-json)))
        (:div :style "display:none"
          (str (the req-control html-string))
          (:div :id "cv-payload-host" (str (the payload-section div))))
        (:script
         (str (cv-client-js
               (the (gdl-ajax-call :function-key :generate-puzzle
                                   :quiet? t
                                   :form-controls (list (the req-control))))
               (symbol-name (the req-control id)))))))))
  :functions
  ((generate-puzzle ()
     (let* ((raw (or (the req-control value) ""))
            (json (handler-case (cv-handle-generate-request raw)
                    (error () (cv-puzzle-to-json (cv-generate-daily-themed))))))
       (the (set-slot! :payload-json json))
       (the (set-slot! :payload-seq (1+ (the payload-seq)))))
     nil))
  :objects
  ((req-control :type 'text-form-control :default "" :domain :string)
   (payload-section :type 'base-html-div :inner-html (the payload-html))))
