;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/page.lisp -- Editorial CSS stylesheet (Light / Parlor Sepia / Dark + Print),
;;; HTML shell helpers, and 100% Parenscript client player for Cruciverb.

(in-package :cruciverb)

(defparameter *cv-favicon-data-uri*
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 64 64'%3E%3Crect width='64' height='64' rx='12' fill='%231c1917'/%3E%3Crect x='4' y='4' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3Crect x='24' y='4' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3Crect x='4' y='24' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3Crect x='24' y='24' width='16' height='16' rx='2' fill='%23f2c94c'/%3E%3Cpath fill='%231c1917' d='M32 26.5L33.6 30.4L37.5 32L33.6 33.6L32 37.5L30.4 33.6L26.5 32L30.4 30.4Z'/%3E%3Crect x='44' y='24' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3Crect x='24' y='44' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3Crect x='44' y='44' width='16' height='16' rx='2' fill='%23fbf8f1'/%3E%3C/svg%3E"
  "Inline SVG favicon data URI for Cruciverb.")

(defun cv-html-esc (s)
  (with-output-to-string (out)
    (loop for ch across (or s "")
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&#39;" out))
               (t (write-char ch out))))))

;;; ---------------- Editorial Stylesheet ----------------

(defparameter *cv-css*
  "
/* Cruciverb -- Editorial Crossword Player (Light, Parlor Sepia, Dark) */
:root, .cv-app[data-skin='light'] {
  --cv-bg: #ffffff;
  --cv-surface: #f8f9fa;
  --cv-card: #ffffff;
  --cv-ink: #121212;
  --cv-muted: #5a6270;
  --cv-border: #d8dde4;
  --cv-border-strong: #121212;
  --cv-masthead-bg: #ffffff;
  --cv-masthead-ink: #121212;
  --cv-accent: #1d4ed8;
  --cv-accent-soft: #e8f1ff;
  --cv-cell-bg: #ffffff;
  --cv-cell-black: #121212;
  --cv-cell-word: #cfe5ff;
  --cv-cell-active: #ffda00;
  --cv-cell-shaded: #edf1f7;
  --cv-cell-shaded-word: #bdd9fb;
  --cv-cell-shaded-active: #f7cd00;
  --cv-clue-bar-bg: #dcebff;
  --cv-clue-bar-ink: #121212;
  --cv-pencil: #64748b;
  --cv-checked: #1d4ed8;
  --cv-error: #dc2626;
  --cv-reveal: #2563eb;
  --cv-gold: #c98a00;
  --cv-kbd-bg: #e5e7eb;
  --cv-kbd-key: #ffffff;
  --cv-kbd-ink: #111827;
  --cv-shadow: 0 10px 30px rgba(15, 23, 42, .12);
}

.cv-app[data-skin='sepia'] {
  --cv-bg: #fbf6ec;
  --cv-surface: #f3ead8;
  --cv-card: #fdf9f1;
  --cv-ink: #24180e;
  --cv-muted: #6c5740;
  --cv-border: #d6c5a7;
  --cv-border-strong: #2b190d;
  --cv-masthead-bg: #2b190d;
  --cv-masthead-ink: #fbf6ec;
  --cv-accent: #8a6522;
  --cv-accent-soft: #efe3c6;
  --cv-cell-bg: #fffdf8;
  --cv-cell-black: #2b190d;
  --cv-cell-word: #eadec5;
  --cv-cell-active: #e8c468;
  --cv-cell-shaded: #f3e8d0;
  --cv-cell-shaded-word: #e0cfa8;
  --cv-cell-shaded-active: #dfb550;
  --cv-clue-bar-bg: #efe3c6;
  --cv-clue-bar-ink: #24180e;
  --cv-pencil: #7a6855;
  --cv-checked: #7c5210;
  --cv-error: #b91c1c;
  --cv-reveal: #8a6522;
  --cv-gold: #b47b11;
  --cv-kbd-bg: #e5d8be;
  --cv-kbd-key: #fdf9f1;
  --cv-kbd-ink: #24180e;
  --cv-shadow: 0 12px 32px rgba(43, 25, 13, .18);
}

.cv-app[data-skin='dark'] {
  --cv-bg: #111317;
  --cv-surface: #191d24;
  --cv-card: #1d222b;
  --cv-ink: #f1f5f9;
  --cv-muted: #94a3b8;
  --cv-border: #2e3645;
  --cv-border-strong: #475569;
  --cv-masthead-bg: #161a21;
  --cv-masthead-ink: #f8fafc;
  --cv-accent: #60a5fa;
  --cv-accent-soft: #1f334d;
  --cv-cell-bg: #1e242e;
  --cv-cell-black: #07080b;
  --cv-cell-word: #254368;
  --cv-cell-active: #c89a1c;
  --cv-cell-shaded: #28303e;
  --cv-cell-shaded-word: #2f517a;
  --cv-cell-shaded-active: #b88b12;
  --cv-clue-bar-bg: #1e334d;
  --cv-clue-bar-ink: #f8fafc;
  --cv-pencil: #94a3b8;
  --cv-checked: #60a5fa;
  --cv-error: #f87171;
  --cv-reveal: #60a5fa;
  --cv-gold: #fbbf24;
  --cv-kbd-bg: #0f1217;
  --cv-kbd-key: #272e3a;
  --cv-kbd-ink: #f1f5f9;
  --cv-shadow: 0 14px 36px rgba(0, 0, 0, .48);
}

html, body {
  margin: 0;
  padding: 0;
  background: var(--cv-bg);
  color: var(--cv-ink);
  -webkit-font-smoothing: antialiased;
}
#demo-busy-overlay { display: none !important; }

.cv-app {
  min-height: 100vh;
  background: var(--cv-bg);
  color: var(--cv-ink);
  font-family: system-ui, -apple-system, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  display: flex;
  flex-direction: column;
  box-sizing: border-box;
}
.cv-app *, .cv-app *::before, .cv-app *::after { box-sizing: border-box; }

/* Masthead Header */
.cv-masthead {
  background: var(--cv-masthead-bg);
  color: var(--cv-masthead-ink);
  border-bottom: 1px solid var(--cv-border);
  position: sticky;
  top: 0;
  z-index: 40;
}
.cv-masthead-inner {
  max-width: 1220px;
  margin: 0 auto;
  padding: 10px 18px;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 12px;
  flex-wrap: wrap;
}
.cv-brand {
  display: flex;
  align-items: baseline;
  gap: 12px;
  min-width: 0;
}
.cv-wordmark {
  font-family: Georgia, 'Times New Roman', serif;
  font-size: 27px;
  font-weight: 700;
  letter-spacing: -0.02em;
  margin: 0;
  line-height: 1;
}
.cv-date-pill {
  font-size: 12.5px;
  font-weight: 600;
  opacity: .78;
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}

/* Toolbar Controls */
.cv-toolbar {
  display: flex;
  align-items: center;
  gap: 7px;
  flex-wrap: wrap;
}
.cv-timer-box {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  padding: 5px 10px;
  border-radius: 999px;
  border: 1px solid var(--cv-border);
  background: var(--cv-card);
  color: var(--cv-ink);
  font-variant-numeric: tabular-nums;
  font-size: 13.5px;
  font-weight: 700;
}
.cv-star-badge {
  color: var(--cv-gold);
  font-size: 14px;
  line-height: 1;
}
.cv-star-badge.cv-star-off { opacity: .28; filter: grayscale(1); }

.cv-btn {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  gap: 5px;
  padding: 6px 11px;
  border-radius: 7px;
  border: 1px solid var(--cv-border);
  background: var(--cv-card);
  color: var(--cv-ink);
  font-size: 13px;
  font-weight: 600;
  cursor: pointer;
  line-height: 1.2;
  transition: background .12s, border-color .12s, transform .06s;
  white-space: nowrap;
}
.cv-btn:hover { background: var(--cv-surface); border-color: var(--cv-accent); }
.cv-btn:active { transform: translateY(1px); }
.cv-btn-primary {
  background: var(--cv-accent);
  border-color: var(--cv-accent);
  color: #ffffff;
}
.cv-btn-primary:hover { filter: brightness(1.08); background: var(--cv-accent); color: #ffffff; }
.cv-btn-active {
  background: var(--cv-accent-soft);
  border-color: var(--cv-accent);
  color: var(--cv-accent);
}
.cv-btn-icon {
  padding: 5px 8px;
  min-width: 30px;
}

/* Segmented Skin Switcher */
.cv-skin-seg {
  display: inline-flex;
  border: 1px solid var(--cv-border);
  border-radius: 7px;
  overflow: hidden;
  background: var(--cv-card);
}
.cv-skin-seg button {
  border: none;
  background: transparent;
  color: var(--cv-ink);
  font-size: 12px;
  font-weight: 600;
  padding: 5px 9px;
  cursor: pointer;
}
.cv-skin-seg button.cv-on {
  background: var(--cv-accent);
  color: #ffffff;
}

/* Dropdown Menus */
.cv-menu-wrap { position: relative; display: inline-flex; }
.cv-menu-pop {
  position: absolute;
  top: calc(100% + 6px);
  right: 0;
  min-width: 175px;
  background: var(--cv-card);
  color: var(--cv-ink);
  border: 1px solid var(--cv-border);
  border-radius: 10px;
  box-shadow: var(--cv-shadow);
  padding: 6px;
  display: none;
  flex-direction: column;
  gap: 2px;
  z-index: 60;
}
.cv-menu-pop.cv-open { display: flex; }
.cv-menu-item {
  width: 100%;
  text-align: left;
  border: none;
  background: transparent;
  color: var(--cv-ink);
  padding: 7px 10px;
  border-radius: 6px;
  font-size: 13px;
  font-weight: 500;
  cursor: pointer;
  display: flex;
  align-items: center;
  justify-content: space-between;
}
.cv-menu-item:hover { background: var(--cv-surface); }
.cv-menu-sep { height: 1px; background: var(--cv-border); margin: 4px 2px; }

/* Main Editorial Workspace */
.cv-main {
  flex: 1;
  width: 100%;
  max-width: 1220px;
  margin: 0 auto;
  padding: 16px 18px 24px;
}

.cv-puz-header {
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: 12px;
  flex-wrap: wrap;
  margin-bottom: 12px;
  padding-bottom: 10px;
  border-bottom: 1px solid var(--cv-border);
}
.cv-puz-title-wrap { min-width: 0; }
.cv-puz-title {
  font-family: Georgia, 'Times New Roman', serif;
  font-size: 23px;
  font-weight: 700;
  margin: 0 0 2px;
  line-height: 1.2;
}
.cv-puz-sub {
  font-size: 13.5px;
  color: var(--cv-muted);
  margin: 0;
}
.cv-puz-meta {
  display: flex;
  align-items: center;
  gap: 8px;
  flex-wrap: wrap;
}
.cv-chip {
  display: inline-flex;
  align-items: center;
  gap: 4px;
  padding: 3px 9px;
  border-radius: 999px;
  font-size: 12px;
  font-weight: 600;
  background: var(--cv-surface);
  border: 1px solid var(--cv-border);
  color: var(--cv-ink);
}
.cv-progress-wrap {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  font-size: 12px;
  font-weight: 600;
  color: var(--cv-muted);
}
.cv-progress-bar {
  width: 78px;
  height: 6px;
  border-radius: 999px;
  background: var(--cv-border);
  overflow: hidden;
}
.cv-progress-fill {
  height: 100%;
  background: var(--cv-accent);
  width: 0%;
  transition: width .2s ease;
}

.cv-notice {
  background: var(--cv-accent-soft);
  border: 1px solid var(--cv-accent);
  color: var(--cv-ink);
  border-radius: 8px;
  padding: 8px 12px;
  font-size: 13px;
  margin-bottom: 12px;
  display: none;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
}
.cv-notice.cv-show { display: flex; }

/* 2-Column Editorial Layout */
.cv-workspace {
  display: grid;
  grid-template-columns: minmax(340px, 540px) 1fr;
  gap: 24px;
  align-items: start;
}

/* Left Column: Active Clue Banner + Grid */
.cv-board-col {
  display: flex;
  flex-direction: column;
  gap: 10px;
}
.cv-clue-banner {
  background: var(--cv-clue-bar-bg);
  color: var(--cv-clue-bar-ink);
  border-radius: 8px;
  padding: 11px 14px;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
  min-height: 48px;
  border: 1px solid var(--cv-border);
}
.cv-clue-banner-body {
  display: flex;
  align-items: baseline;
  gap: 9px;
  min-width: 0;
  flex: 1;
  cursor: pointer;
}
.cv-clue-banner-num {
  font-weight: 800;
  font-size: 14px;
  letter-spacing: .02em;
  white-space: nowrap;
}
.cv-clue-banner-text {
  font-size: 15px;
  line-height: 1.32;
  font-weight: 500;
}
.cv-clue-nav-btn {
  display: none;
  border: none;
  background: transparent;
  color: inherit;
  font-size: 20px;
  font-weight: 700;
  padding: 2px 8px;
  cursor: pointer;
  border-radius: 6px;
}
.cv-clue-nav-btn:hover { background: rgba(0,0,0,.08); }

/* Square Crossword Grid */
.cv-grid-frame {
  position: relative;
  width: 100%;
  aspect-ratio: 1 / 1;
  border: 2.5px solid var(--cv-border-strong);
  background: var(--cv-border-strong);
  border-radius: 3px;
  overflow: hidden;
  user-select: none;
  -webkit-user-select: none;
  touch-action: manipulation;
  box-shadow: 0 4px 16px rgba(0,0,0,.08);
}
.cv-app[data-skin='sepia'] .cv-grid-frame {
  border-width: 5px;
  border-radius: 6px;
  box-shadow: 0 8px 22px rgba(43,25,13,.22);
}
.cv-grid {
  display: grid;
  width: 100%;
  height: 100%;
  gap: 1px;
  background: var(--cv-border-strong);
}
.cv-grid.cv-blurred { filter: blur(9px); pointer-events: none; }

.cv-cell {
  position: relative;
  background: var(--cv-cell-bg);
  color: var(--cv-ink);
  display: flex;
  align-items: center;
  justify-content: center;
  cursor: pointer;
  overflow: hidden;
  transition: background .07s;
}
.cv-cell.cv-black {
  background: var(--cv-cell-black);
  cursor: default;
}
.cv-cell.cv-shaded { background: var(--cv-cell-shaded); }
.cv-cell.cv-shaded::before {
  content: '';
  position: absolute;
  inset: 7%;
  border-radius: 50%;
  border: 1.2px solid rgba(120, 130, 145, .36);
  pointer-events: none;
}
.cv-cell.cv-in-word { background: var(--cv-cell-word); }
.cv-cell.cv-shaded.cv-in-word { background: var(--cv-cell-shaded-word); }
.cv-cell.cv-active { background: var(--cv-cell-active); }
.cv-cell.cv-shaded.cv-active { background: var(--cv-cell-shaded-active); }

.cv-cell-num {
  position: absolute;
  top: 2px;
  left: 3px;
  font-size: var(--cv-num-fs, 10px);
  font-weight: 700;
  line-height: 1;
  color: var(--cv-ink);
  opacity: .84;
  pointer-events: none;
}
.cv-cell-letter {
  font-size: var(--cv-let-fs, 24px);
  font-weight: 700;
  line-height: 1;
  padding-top: 12%;
  text-transform: uppercase;
  pointer-events: none;
}
.cv-cell.cv-pencil .cv-cell-letter {
  color: var(--cv-pencil);
  font-style: italic;
  font-weight: 600;
}
.cv-cell.cv-checked .cv-cell-letter { color: var(--cv-checked); }
.cv-cell.cv-wrong::after {
  content: '';
  position: absolute;
  inset: 0;
  pointer-events: none;
  background: linear-gradient(to top left, transparent calc(50% - 1.15px), var(--cv-error) calc(50% - 1.15px), var(--cv-error) calc(50% + 1.15px), transparent calc(50% + 1.15px));
}
.cv-cell.cv-revealed .cv-cell-letter { color: var(--cv-reveal); }
.cv-cell.cv-revealed .cv-dogear {
  position: absolute;
  top: 0;
  right: 0;
  width: 0;
  height: 0;
  border-style: solid;
  border-width: 0 10px 10px 0;
  border-color: transparent var(--cv-reveal) transparent transparent;
  pointer-events: none;
}

/* Pause Curtain */
.cv-pause-overlay {
  position: absolute;
  inset: 0;
  background: rgba(15, 23, 42, .45);
  display: none;
  flex-direction: column;
  align-items: center;
  justify-content: center;
  gap: 12px;
  z-index: 15;
  color: #ffffff;
  text-align: center;
  padding: 20px;
}
.cv-pause-overlay.cv-open { display: flex; }
.cv-pause-overlay h3 {
  font-family: Georgia, serif;
  font-size: 24px;
  margin: 0;
}

/* Right Column: Dual Clue Lists */
.cv-clues-col {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 18px;
}
.cv-clue-pane {
  background: var(--cv-card);
  border: 1px solid var(--cv-border);
  border-radius: 10px;
  overflow: hidden;
  display: flex;
  flex-direction: column;
  max-height: 598px;
}
.cv-clue-pane-head {
  padding: 9px 13px;
  font-size: 12px;
  font-weight: 800;
  letter-spacing: .09em;
  text-transform: uppercase;
  border-bottom: 1px solid var(--cv-border);
  background: var(--cv-surface);
  color: var(--cv-ink);
}
.cv-clue-list {
  list-style: none;
  margin: 0;
  padding: 4px 0;
  overflow-y: auto;
  flex: 1;
}
.cv-clue-item {
  display: flex;
  align-items: baseline;
  gap: 8px;
  padding: 7px 12px;
  cursor: pointer;
  font-size: 13.5px;
  line-height: 1.35;
  border-left: 3.5px solid transparent;
  transition: background .08s;
}
.cv-clue-item:hover { background: var(--cv-surface); }
.cv-clue-item.cv-clue-active {
  background: var(--cv-cell-word);
  border-left-color: var(--cv-accent);
  font-weight: 600;
}
.cv-clue-item.cv-clue-cross {
  border-left-color: var(--cv-accent);
  background: var(--cv-surface);
}
.cv-clue-item.cv-clue-done { opacity: .52; }
.cv-clue-item.cv-clue-done .cv-clue-txt { text-decoration: line-through; text-decoration-color: rgba(120,120,120,.45); }
.cv-clue-num {
  min-width: 22px;
  font-weight: 800;
  text-align: right;
  font-size: 12.5px;
  color: var(--cv-ink);
}
.cv-clue-txt { flex: 1; }
.cv-clue-star { color: var(--cv-gold); font-weight: 700; }

/* Custom Touch QWERTY Keyboard (Mobile Only) */
.cv-mobile-kbd {
  display: none;
  position: fixed;
  left: 0;
  right: 0;
  bottom: 0;
  background: var(--cv-kbd-bg);
  border-top: 1px solid var(--cv-border);
  padding: 6px 4px calc(8px + env(safe-area-inset-bottom, 0px));
  z-index: 45;
  flex-direction: column;
  gap: 5px;
  user-select: none;
  -webkit-user-select: none;
}
.cv-kbd-row {
  display: flex;
  justify-content: center;
  gap: 4px;
  width: 100%;
  max-width: 500px;
  margin: 0 auto;
}
.cv-kbd-key {
  flex: 1;
  min-width: 0;
  height: 43px;
  border: none;
  border-radius: 6px;
  background: var(--cv-kbd-key);
  color: var(--cv-kbd-ink);
  font-size: 16px;
  font-weight: 700;
  cursor: pointer;
  touch-action: manipulation;
  box-shadow: 0 1px 0 rgba(0,0,0,.18);
  display: inline-flex;
  align-items: center;
  justify-content: center;
  padding: 0;
}
.cv-kbd-key:active { transform: scale(.95); filter: brightness(.92); }
.cv-kbd-key.cv-kbd-wide { flex: 1.5; font-size: 14px; background: var(--cv-surface); }
.cv-kbd-key.cv-kbd-pencil-on { background: var(--cv-accent); color: #ffffff; }

/* Modals */
.cv-modal-bg {
  position: fixed;
  inset: 0;
  background: rgba(15, 23, 42, .56);
  display: none;
  align-items: center;
  justify-content: center;
  z-index: 80;
  padding: 16px;
}
.cv-modal-bg.cv-open { display: flex; }
.cv-modal {
  width: 100%;
  max-width: 720px;
  max-height: 90vh;
  background: var(--cv-card);
  color: var(--cv-ink);
  border: 1px solid var(--cv-border);
  border-radius: 14px;
  box-shadow: var(--cv-shadow);
  display: flex;
  flex-direction: column;
  overflow: hidden;
}
.cv-modal-sm { max-width: 470px; }
.cv-modal-head {
  padding: 14px 18px;
  border-bottom: 1px solid var(--cv-border);
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
}
.cv-modal-head h2 {
  font-family: Georgia, serif;
  font-size: 21px;
  margin: 0;
}
.cv-modal-body {
  padding: 16px 18px 20px;
  overflow-y: auto;
}
.cv-tabs {
  display: flex;
  gap: 6px;
  border-bottom: 1px solid var(--cv-border);
  margin-bottom: 14px;
}
.cv-tab {
  border: none;
  background: transparent;
  color: var(--cv-muted);
  font-size: 13.5px;
  font-weight: 700;
  padding: 8px 12px;
  border-bottom: 2.5px solid transparent;
  cursor: pointer;
}
.cv-tab.cv-on {
  color: var(--cv-accent);
  border-bottom-color: var(--cv-accent);
}
.cv-tab-panel { display: none; }
.cv-tab-panel.cv-on { display: block; }

.cv-daily-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(230px, 1fr));
  gap: 12px;
}
.cv-pick-card {
  border: 1px solid var(--cv-border);
  background: var(--cv-surface);
  border-radius: 10px;
  padding: 14px;
  display: flex;
  flex-direction: column;
  gap: 6px;
  cursor: pointer;
  text-align: left;
  color: var(--cv-ink);
  transition: border-color .12s, transform .08s;
}
.cv-pick-card:hover { border-color: var(--cv-accent); transform: translateY(-1px); }
.cv-pick-card.cv-selected { border-color: var(--cv-accent); background: var(--cv-accent-soft); }
.cv-pick-card-title { font-family: Georgia, serif; font-size: 16px; font-weight: 700; }
.cv-pick-card-sub { font-size: 12.5px; color: var(--cv-muted); line-height: 1.35; }

.cv-theme-grid {
  display: grid;
  grid-template-columns: repeat(auto-fill, minmax(195px, 1fr));
  gap: 8px;
  margin-bottom: 14px;
}
.cv-form-row {
  display: flex;
  flex-wrap: wrap;
  gap: 10px;
  align-items: center;
  margin-bottom: 12px;
}
.cv-label { font-size: 12.5px; font-weight: 700; color: var(--cv-muted); display: block; margin-bottom: 4px; }
.cv-input, .cv-select {
  padding: 7px 10px;
  border-radius: 7px;
  border: 1px solid var(--cv-border);
  background: var(--cv-bg);
  color: var(--cv-ink);
  font-size: 13.5px;
  font-family: inherit;
}
.cv-custom-row {
  display: grid;
  grid-template-columns: 150px 1fr;
  gap: 8px;
  margin-bottom: 8px;
}

/* Solved Celebration */
.cv-solved-hero {
  text-align: center;
  padding: 8px 4px 12px;
}
.cv-solved-star {
  font-size: 52px;
  line-height: 1;
  color: var(--cv-gold);
  margin-bottom: 6px;
}
.cv-solved-time {
  font-size: 32px;
  font-weight: 800;
  font-variant-numeric: tabular-nums;
  margin: 6px 0 4px;
}
.cv-stats-strip {
  display: grid;
  grid-template-columns: repeat(3, 1fr);
  gap: 8px;
  margin: 14px 0 16px;
}
.cv-stat-box {
  background: var(--cv-surface);
  border: 1px solid var(--cv-border);
  border-radius: 9px;
  padding: 10px 6px;
  text-align: center;
}
.cv-stat-val { font-size: 20px; font-weight: 800; }
.cv-stat-lbl { font-size: 11px; color: var(--cv-muted); text-transform: uppercase; letter-spacing: .05em; }

/* Toast */
.cv-toast {
  position: fixed;
  bottom: 20px;
  left: 50%;
  transform: translateX(-50%) translateY(20px);
  background: #121212;
  color: #ffffff;
  padding: 9px 16px;
  border-radius: 999px;
  font-size: 13px;
  font-weight: 600;
  opacity: 0;
  pointer-events: none;
  transition: opacity .2s, transform .2s;
  z-index: 95;
}
.cv-toast.cv-show { opacity: 1; transform: translateX(-50%) translateY(0); }

/* Editorial Colophon Footer */
.cv-footer {
  border-top: 1px solid var(--cv-border);
  padding: 14px 18px;
  text-align: center;
  font-size: 12.5px;
  color: var(--cv-muted);
  margin-top: auto;
}
.cv-footer a {
  color: var(--cv-ink);
  font-weight: 600;
  text-decoration: underline;
  text-underline-offset: 2px;
}

/* Mobile layout (<= 768px) */
@media (max-width: 768px) {
  .cv-app { padding-bottom: 176px; overflow-x: hidden; }
  .cv-masthead-inner { padding: 8px 10px; gap: 6px; }
  .cv-wordmark { font-size: 21px; }
  .cv-date-pill { display: none; }
  .cv-skin-seg { display: none; }
  .cv-hide-sm { display: none; }
  .cv-main { padding: 8px 10px 14px; }
  .cv-puz-header { margin-bottom: 8px; padding-bottom: 6px; gap: 6px; }
  .cv-puz-title { font-size: 17px; }
  .cv-puz-sub { font-size: 12px; }
  .cv-workspace { grid-template-columns: 1fr; gap: 10px; }
  .cv-board-col { gap: 8px; }
  /* On mobile, grid sits above the Active Clue Banner right over QWERTY keyboard */
  .cv-grid-frame { order: 1; max-width: 368px; margin: 0 auto; }
  .cv-clue-banner { order: 2; padding: 8px 6px; min-height: 44px; }
  .cv-clue-banner-text { font-size: 13.5px; }
  .cv-clue-nav-btn { display: inline-flex; }
  .cv-clues-col { display: none; }
  .cv-clues-col.cv-mobile-clues-open { display: grid; grid-template-columns: 1fr; margin-top: 8px; }
  .cv-mobile-kbd { display: flex; }
  .cv-custom-row { grid-template-columns: 1fr; }
  .cv-footer { padding: 10px 12px; font-size: 11.5px; }
  .cv-toast { bottom: auto; top: 64px; }
}

/* Print Newspaper Sheet */
@media print {
  .cv-masthead, .cv-toolbar, .cv-mobile-kbd, .cv-clue-banner, .cv-modal-bg, .cv-toast, .cv-notice { display: none !important; }
  .cv-app { background: #ffffff !important; color: #000000 !important; padding: 0 !important; }
  .cv-workspace { grid-template-columns: 360px 1fr !important; gap: 18px !important; }
  .cv-grid-frame { border: 2px solid #000000 !important; box-shadow: none !important; }
  .cv-cell { background: #ffffff !important; color: #000000 !important; }
  .cv-cell.cv-black { background: #000000 !important; -webkit-print-color-adjust: exact; print-color-adjust: exact; }
  .cv-clues-col { display: grid !important; grid-template-columns: 1fr 1fr !important; }
  .cv-clue-pane { max-height: none !important; border: none !important; }
  .cv-clue-item { padding: 3px 4px !important; font-size: 11px !important; }
}
")

;;; ---------------- 100% Parenscript Client Engine ----------------

(defun cv-client-js (gen-call req-input-id)
  "Compile the complete Cruciverb interactive player in Parenscript."
  (let ((body
          (ps:ps
            (let* ((puz nil)
                   (boot nil)
                   (grid nil)
                   (pencil-map nil)
                   (checked-map nil)
                   (wrong-map nil)
                   (revealed-map nil)
                   (cur-r 0)
                   (cur-c 0)
                   (cur-dir "across")
                   (pencil-mode false)
                   (autocheck false)
                   (used-assist false)
                   (solved false)
                   (paused false)
                   (timer-started false)
                   (elapsed 0)
                   (timer-id nil)
                   (muted false)
                   (skin "light")
                   (selected-theme "lisp")
                   (last-seq "0")
                   (toast-timer nil)
                   (cell-els nil))

              (defun $ (id) (ps:chain document (get-element-by-id id)))

              (defun ls-get (k fallback)
                (let ((out fallback))
                  (ps:try
                   (let ((v (ps:chain window local-storage (get-item k))))
                     (when (not (null v)) (setf out v)))
                   (:catch (e) nil))
                  out))

              (defun ls-set (k v)
                (ps:try
                 (ps:chain window local-storage (set-item k v))
                 (:catch (e) nil))
                nil)

              (defun show-toast (msg)
                (let ((el ($ "cv-toast")))
                  (when el
                    (setf (ps:chain el text-content) msg)
                    (ps:chain el class-list (add "cv-show"))
                    (when toast-timer (clear-timeout toast-timer))
                    (setf toast-timer
                          (set-timeout
                           (lambda () (ps:chain el class-list (remove "cv-show")))
                           2400)))))

              (defun format-time (secs)
                (let* ((m (ps:chain -math (floor (/ secs 60))))
                       (s (rem secs 60)))
                  (+ m ":" (if (< s 10) (+ "0" s) (+ "" s)))))

              (defun load-stats ()
                (let ((out (ps:create solved 0 gold 0 streak 0 last-daily "" done (ps:create))))
                  (ps:try
                   (let ((raw (ls-get "cv_stats_v1" "")))
                     (when (> (ps:chain raw length) 0)
                       (setf out (ps:chain -j-s-o-n (parse raw)))))
                   (:catch (e) nil))
                  out))

              ;; The UTC date string (YYYY-MM-DD) of the day before D, or "".
              (defun day-before (d)
                (let ((ms (ps:chain -date (parse (+ d "T00:00:00Z")))))
                  (if (is-na-n ms)
                      ""
                      (ps:chain (ps:new (-date (- ms 86400000))) (to-i-s-o-string) (slice 0 10)))))

              ;; ST's streak while it is alive (its last daily solved today or
              ;; yesterday, by the server's date), else 0.
              (defun current-streak (st)
                (let ((today (and boot (ps:chain boot today)))
                      (prev (or (ps:chain st last-daily) "")))
                  (if (or (not today) (= prev today) (= prev (day-before today)))
                      (or (ps:chain st streak) 0)
                      0)))

              (defun save-stats (st)
                (ls-set "cv_stats_v1" (ps:chain -j-s-o-n (stringify st))))

              (defun play-chime ()
                (when muted (return-from play-chime nil))
                (ps:try
                 (let* ((ctx-ctor (or (ps:chain window -audio-context)
                                      (ps:chain window webkit-audio-context))))
                   (when ctx-ctor
                     (let* ((ctx (ps:new (ctx-ctor)))
                            (notes (array 523.25 659.25 783.99 1046.5))
                            (now (ps:chain ctx current-time)))
                       (dotimes (i (ps:chain notes length))
                         (let ((osc (ps:chain ctx (create-oscillator)))
                               (gain (ps:chain ctx (create-gain)))
                               (t0 (+ now (* i 0.11))))
                           (setf (ps:chain osc type) "triangle")
                           (ps:chain osc frequency (set-value-at-time (aref notes i) t0))
                           (ps:chain gain gain (set-value-at-time 0.001 t0))
                           (ps:chain gain gain (exponential-ramp-to-value-at-time 0.14 (+ t0 0.03)))
                           (ps:chain gain gain (exponential-ramp-to-value-at-time 0.0001 (+ t0 0.55)))
                           (ps:chain osc (connect gain))
                           (ps:chain gain (connect (ps:chain ctx destination)))
                           (ps:chain osc (start t0))
                           (ps:chain osc (stop (+ t0 0.58))))))))
                 (:catch (e) nil))
                nil)

              (defun is-black (r c)
                (or (< r 0) (< c 0)
                    (>= r (ps:chain puz size))
                    (>= c (ps:chain puz size))
                    (= (ps:chain (aref (ps:chain puz solution) r) (char-at c)) "#")))

              (defun is-shaded (r c)
                (let ((sh (ps:chain puz shaded)))
                  (dotimes (i (ps:chain sh length))
                    (let ((pt (aref sh i)))
                      (when (and (= (aref pt 0) r) (= (aref pt 1) c))
                        (return-from is-shaded true))))
                  false))

              (defun clue-for-cell (r c dir)
                (let ((list (if (= dir "across") (ps:chain puz across) (ps:chain puz down))))
                  (dotimes (i (ps:chain list length))
                    (let ((e (aref list i)))
                      (if (= dir "across")
                          (when (and (= (ps:chain e row) r)
                                     (>= c (ps:chain e col))
                                     (< c (+ (ps:chain e col) (ps:chain e len))))
                            (return-from clue-for-cell e))
                          (when (and (= (ps:chain e col) c)
                                     (>= r (ps:chain e row))
                                     (< r (+ (ps:chain e row) (ps:chain e len))))
                            (return-from clue-for-cell e)))))
                  nil))

              (defun cells-of-clue (entry dir)
                (let ((out (array)))
                  (when entry
                    (dotimes (k (ps:chain entry len))
                      (if (= dir "across")
                          (ps:chain out (push (array (ps:chain entry row) (+ (ps:chain entry col) k))))
                          (ps:chain out (push (array (+ (ps:chain entry row) k) (ps:chain entry col)))))))
                  out))

              (defun clue-filled-p (entry dir)
                (let ((cs (cells-of-clue entry dir)))
                  (dotimes (i (ps:chain cs length))
                    (let ((pt (aref cs i)))
                      (when (= (aref (aref grid (aref pt 0)) (aref pt 1)) "")
                        (return-from clue-filled-p false))))
                  true))

              (defun save-progress ()
                (when (not puz) (return-from save-progress nil))
                (let ((payload (ps:create :grid grid
                                          :pencil pencil-map
                                          :checked checked-map
                                          :wrong wrong-map
                                          :revealed revealed-map
                                          :elapsed elapsed
                                          used-assist used-assist
                                          :solved solved)))
                  (ls-set (+ "cv_puz_" (ps:chain puz id))
                          (ps:chain -j-s-o-n (stringify payload)))))

              (defun start-timer-if-needed ()
                (when (and (not timer-started) (not solved) (not paused))
                  (setf timer-started true)
                  (when timer-id (clear-interval timer-id))
                  (setf timer-id
                        (set-interval
                         (lambda ()
                           (when (and (not paused) (not solved))
                             (incf elapsed)
                             (update-timer-ui)
                             (when (= (rem elapsed 5) 0) (save-progress))))
                         1000))))

              (defun update-timer-ui ()
                (let ((tel ($ "cv-timer-val"))
                      (star ($ "cv-gold-star")))
                  (when tel (setf (ps:chain tel text-content) (format-time elapsed)))
                  (when star
                    (if used-assist
                        (ps:chain star class-list (add "cv-star-off"))
                        (ps:chain star class-list (remove "cv-star-off"))))))

              (defun update-progress-ui ()
                (let ((tot 0) (filled 0) (n (ps:chain puz size)))
                  (dotimes (r n)
                    (dotimes (c n)
                      (when (not (is-black r c))
                        (incf tot)
                        (when (> (ps:chain (aref (aref grid r) c) length) 0)
                          (incf filled)))))
                  (let ((pt ($ "cv-progress-txt"))
                        (pf ($ "cv-progress-fill")))
                    (when pt (setf (ps:chain pt text-content) (+ filled "/" tot)))
                    (when pf (setf (ps:chain pf style width) (+ (ps:chain -math (round (* 100 (/ filled (or tot 1))))) "%"))))))

              (defun render-clue-lists ()
                (let ((alist ($ "cv-across-list"))
                      (dlist ($ "cv-down-list")))
                  (when alist (setf (ps:chain alist inner-h-t-m-l) ""))
                  (when dlist (setf (ps:chain dlist inner-h-t-m-l) ""))
                  (labels
                      ((fill-list (ul entries dir)
                         (when (not ul) (return-from fill-list nil))
                         (dotimes (i (ps:chain entries length))
                           (let* ((e (aref entries i))
                                  (li (ps:chain document (create-element "li")))
                                  (sn (ps:chain document (create-element "span")))
                                  (st (ps:chain document (create-element "span"))))
                             (setf (ps:chain li class-name) "cv-clue-item")
                             (ps:chain li (set-attribute "data-dir" dir))
                             (ps:chain li (set-attribute "data-num" (+ "" (ps:chain e num))))
                             (setf (ps:chain sn class-name) "cv-clue-num")
                             (setf (ps:chain sn text-content) (+ "" (ps:chain e num)))
                             (setf (ps:chain st class-name) "cv-clue-txt")
                             (setf (ps:chain st text-content) (ps:chain e clue))
                             (ps:chain li (append-child sn))
                             (ps:chain li (append-child st))
                             ((lambda (entry d)
                                (ps:chain li (add-event-listener
                                              "click"
                                              (lambda ()
                                                (select-clue entry d)))))
                              e dir)
                             (ps:chain ul (append-child li))))))
                    (fill-list alist (ps:chain puz across) "across")
                    (fill-list dlist (ps:chain puz down) "down"))))

              (defun select-clue (entry dir)
                (when (not entry) (return-from select-clue nil))
                (setf cur-dir dir)
                (let ((cs (cells-of-clue entry dir))
                      (picked false))
                  (dotimes (i (ps:chain cs length))
                    (let ((pt (aref cs i)))
                      (when (= (aref (aref grid (aref pt 0)) (aref pt 1)) "")
                        (setf cur-r (aref pt 0) cur-c (aref pt 1) picked true)
                        (break))))
                  (when (not picked)
                    (setf cur-r (ps:chain entry row) cur-c (ps:chain entry col))))
                (start-timer-if-needed)
                (refresh-board-ui))

              (defun build-grid-dom ()
                (let* ((g ($ "cv-grid"))
                       (n (ps:chain puz size)))
                  (setf (ps:chain g inner-h-t-m-l) "")
                  (setf (ps:chain g style grid-template-columns) (+ "repeat(" n ", 1fr)"))
                  (setf (ps:chain g style grid-template-rows) (+ "repeat(" n ", 1fr)"))
                  (let ((num-fs (cond ((<= n 5) "13px") ((<= n 9) "10px") (t "9px")))
                        (let-fs (cond ((<= n 5) "34px") ((<= n 9) "22px") (t "18px"))))
                    (ps:chain g style (set-property "--cv-num-fs" num-fs))
                    (ps:chain g style (set-property "--cv-let-fs" let-fs)))
                  (setf cell-els (array))
                  (dotimes (r n)
                    (let ((row-els (array)))
                      (dotimes (c n)
                        (let ((el (ps:chain document (create-element "div"))))
                          (ps:chain el (set-attribute "data-r" (+ "" r)))
                          (ps:chain el (set-attribute "data-c" (+ "" c)))
                          (if (is-black r c)
                              (setf (ps:chain el class-name) "cv-cell cv-black")
                              (progn
                                (setf (ps:chain el class-name)
                                      (if (is-shaded r c) "cv-cell cv-shaded" "cv-cell"))
                                (ps:chain el (set-attribute "role" "gridcell"))
                                (let ((num (aref (aref (ps:chain puz numbers) r) c)))
                                  (when (> num 0)
                                    (let ((ns (ps:chain document (create-element "span"))))
                                      (setf (ps:chain ns class-name) "cv-cell-num")
                                      (setf (ps:chain ns text-content) (+ "" num))
                                      (ps:chain el (append-child ns)))))
                                (let ((ls (ps:chain document (create-element "span")))
                                      (de (ps:chain document (create-element "span"))))
                                  (setf (ps:chain ls class-name) "cv-cell-letter")
                                  (setf (ps:chain de class-name) "cv-dogear")
                                  (ps:chain el (append-child ls))
                                  (ps:chain el (append-child de)))
                                ((lambda (rr cc)
                                   (ps:chain el (add-event-listener
                                                 "click"
                                                 (lambda () (handle-cell-click rr cc)))))
                                 r c)))
                          (ps:chain g (append-child el))
                          (ps:chain row-els (push el))))
                      (ps:chain cell-els (push row-els))))))

              (defun handle-cell-click (r c)
                (when (or paused (is-black r c)) (return-from handle-cell-click nil))
                (start-timer-if-needed)
                (if (and (= r cur-r) (= c cur-c))
                    (setf cur-dir (if (= cur-dir "across") "down" "across"))
                    (setf cur-r r cur-c c))
                (refresh-board-ui))

              (defun refresh-board-ui ()
                (when (not puz) (return-from refresh-board-ui nil))
                (let* ((n (ps:chain puz size))
                       (act-clue (clue-for-cell cur-r cur-c cur-dir))
                       (other-dir (if (= cur-dir "across") "down" "across"))
                       (cross-clue (clue-for-cell cur-r cur-c other-dir))
                       (in-word (ps:create)))
                  (let ((cs (cells-of-clue act-clue cur-dir)))
                    (dotimes (i (ps:chain cs length))
                      (let ((pt (aref cs i)))
                        (setf (aref in-word (+ (aref pt 0) "," (aref pt 1))) true))))
                  (dotimes (r n)
                    (dotimes (c n)
                      (when (not (is-black r c))
                        (let* ((el (aref (aref cell-els r) c))
                               (ls (ps:chain el (query-selector ".cv-cell-letter")))
                               (ch (aref (aref grid r) c))
                               (cls "cv-cell"))
                          (when (is-shaded r c) (setf cls (+ cls " cv-shaded")))
                          (when (aref in-word (+ r "," c)) (setf cls (+ cls " cv-in-word")))
                          (when (and (= r cur-r) (= c cur-c)) (setf cls (+ cls " cv-active")))
                          (when (aref (aref pencil-map r) c) (setf cls (+ cls " cv-pencil")))
                          (when (aref (aref checked-map r) c) (setf cls (+ cls " cv-checked")))
                          (when (aref (aref wrong-map r) c) (setf cls (+ cls " cv-wrong")))
                          (when (aref (aref revealed-map r) c) (setf cls (+ cls " cv-revealed")))
                          (setf (ps:chain el class-name) cls)
                          (when ls (setf (ps:chain ls text-content) ch))))))
                  (let ((bn ($ "cv-banner-num"))
                        (bt ($ "cv-banner-text")))
                    (when act-clue
                      (when bn
                        (setf (ps:chain bn text-content)
                              (+ (ps:chain act-clue num) (if (= cur-dir "across") "A" "D"))))
                      (when bt
                        (setf (ps:chain bt text-content) (ps:chain act-clue clue)))))
                  (let ((items (ps:chain document (query-selector-all ".cv-clue-item"))))
                    (dotimes (i (ps:chain items length))
                      (let* ((li (aref items i))
                             (d (ps:chain li (get-attribute "data-dir")))
                             (num (parse-int (ps:chain li (get-attribute "data-num")) 10))
                             (is-act (and act-clue (= d cur-dir) (= num (ps:chain act-clue num))))
                             (is-cr (and cross-clue (= d other-dir) (= num (ps:chain cross-clue num)))))
                        (ps:chain li class-list (toggle "cv-clue-active" (not (not is-act))))
                        (ps:chain li class-list (toggle "cv-clue-cross" (not (not is-cr))))
                        (let* ((lst (if (= d "across") (ps:chain puz across) (ps:chain puz down)))
                               (ent nil))
                          (dotimes (j (ps:chain lst length))
                            (when (= (ps:chain (aref lst j) num) num)
                              (setf ent (aref lst j))
                              (break)))
                          (when ent
                            (ps:chain li class-list (toggle "cv-clue-done" (clue-filled-p ent d)))))
                        (when is-act
                          (ps:try (ps:chain li (scroll-into-view (ps:create :block "nearest")))
                               (:catch (e) nil))))))
                  (update-progress-ui)
                  (update-timer-ui)))

              (defun find-next-clue (delta)
                (let* ((all (array))
                       (ac (ps:chain puz across))
                       (dn (ps:chain puz down)))
                  (dotimes (i (ps:chain ac length))
                    (ps:chain all (push (ps:create :e (aref ac i) :d "across"))))
                  (dotimes (i (ps:chain dn length))
                    (ps:chain all (push (ps:create :e (aref dn i) :d "down"))))
                  (let ((cur-e (clue-for-cell cur-r cur-c cur-dir))
                        (idx 0)
                        (tot (ps:chain all length)))
                    (dotimes (i tot)
                      (let ((it (aref all i)))
                        (when (and cur-e (= (ps:chain it d) cur-dir)
                                   (= (ps:chain it e num) (ps:chain cur-e num)))
                          (setf idx i)
                          (break))))
                    (dotimes (step tot)
                      (let* ((ni (rem (+ idx (* (+ step 1) delta) (* tot 10)) tot))
                             (cand (aref all ni)))
                        (when (not (clue-filled-p (ps:chain cand e) (ps:chain cand d)))
                          (select-clue (ps:chain cand e) (ps:chain cand d))
                          (return-from find-next-clue nil))))
                    (let* ((ni (rem (+ idx delta (* tot 10)) tot))
                           (cand (aref all ni)))
                      (select-clue (ps:chain cand e) (ps:chain cand d))))))

              ;; WAS-FULL: the word was already filled before this letter, so the
              ;; solver is correcting it and stays in it, one square on.
              (defun advance-after-type (was-full)
                (let* ((act (clue-for-cell cur-r cur-c cur-dir))
                       (cs (cells-of-clue act cur-dir))
                       (pos 0))
                  (dotimes (i (ps:chain cs length))
                    (when (and (= (aref (aref cs i) 0) cur-r)
                               (= (aref (aref cs i) 1) cur-c))
                      (setf pos i)
                      (break)))
                  (when was-full
                    (when (< (+ pos 1) (ps:chain cs length))
                      (let ((pt (aref cs (+ pos 1))))
                        (setf cur-r (aref pt 0) cur-c (aref pt 1))))
                    (return-from advance-after-type nil))
                  (loop for i from (+ pos 1) below (ps:chain cs length)
                        do (let ((pt (aref cs i)))
                             (when (= (aref (aref grid (aref pt 0)) (aref pt 1)) "")
                               (setf cur-r (aref pt 0) cur-c (aref pt 1))
                               (return-from advance-after-type nil))))
                  (dotimes (i pos)
                    (let ((pt (aref cs i)))
                      (when (= (aref (aref grid (aref pt 0)) (aref pt 1)) "")
                        (setf cur-r (aref pt 0) cur-c (aref pt 1))
                        (return-from advance-after-type nil))))
                  (if (clue-filled-p act cur-dir)
                      (find-next-clue 1)
                      (when (< (+ pos 1) (ps:chain cs length))
                        (let ((pt (aref cs (+ pos 1))))
                          (setf cur-r (aref pt 0) cur-c (aref pt 1)))))))

              (defun check-win ()
                (when solved (return-from check-win nil))
                (let ((n (ps:chain puz size)))
                  (dotimes (r n)
                    (dotimes (c n)
                      (when (not (is-black r c))
                        (let ((want (ps:chain (aref (ps:chain puz solution) r) (char-at c))))
                          (when (/= (aref (aref grid r) c) want)
                            (return-from check-win nil))))))
                  (setf solved true)
                  (when timer-id (clear-interval timer-id) (setf timer-id nil))
                  (let* ((st (load-stats))
                         (pid (ps:chain puz id))
                         (gold (not used-assist)))
                    (when (not (aref (ps:chain st done) pid))
                      (setf (aref (ps:chain st done) pid) (if gold "gold" "done"))
                      (incf (ps:chain st solved))
                      (when gold (incf (ps:chain st gold)))
                      (when (and (= (ps:chain puz mode) "daily")
                                 (> (ps:chain puz date length) 0))
                        ;; The streak counts consecutive UTC days: the day after the
                        ;; last daily solved adds one, a later day starts again at one,
                        ;; the same day or an older daily solved late leaves it be.
                        (let ((prev (or (ps:chain st last-daily) ""))
                              (d (ps:chain puz date)))
                          (cond
                            ((= prev (day-before d))
                             (incf (ps:chain st streak))
                             (setf (ps:chain st last-daily) d))
                            ((or (= prev "") (> d prev))
                             (setf (ps:chain st streak) 1
                                   (ps:chain st last-daily) d)))))
                      (save-stats st))
                    (save-progress)
                    (play-chime)
                    (open-solved-modal st gold))))

              (defun type-letter (ch)
                (when (or paused solved (not puz) (is-black cur-r cur-c))
                  (return-from type-letter nil))
                (start-timer-if-needed)
                (let ((was-full (clue-filled-p (clue-for-cell cur-r cur-c cur-dir) cur-dir)))
                  (when (not (aref (aref revealed-map cur-r) cur-c))
                    (setf (aref (aref grid cur-r) cur-c) ch)
                    (setf (aref (aref pencil-map cur-r) cur-c) pencil-mode)
                    (setf (aref (aref wrong-map cur-r) cur-c) false)
                    (setf (aref (aref checked-map cur-r) cur-c) false)
                    (when autocheck
                      (let ((want (ps:chain (aref (ps:chain puz solution) cur-r) (char-at cur-c))))
                        (if (= ch want)
                            (setf (aref (aref checked-map cur-r) cur-c) true)
                            (setf (aref (aref wrong-map cur-r) cur-c) true)))))
                  (advance-after-type was-full))
                (save-progress)
                (refresh-board-ui)
                (check-win))

              (defun handle-backspace ()
                (when (or paused solved (not puz) (is-black cur-r cur-c))
                  (return-from handle-backspace nil))
                (start-timer-if-needed)
                (let ((cur-val (aref (aref grid cur-r) cur-c)))
                  (if (and (> (ps:chain cur-val length) 0)
                           (not (aref (aref revealed-map cur-r) cur-c)))
                      (progn
                        (setf (aref (aref grid cur-r) cur-c) "")
                        (setf (aref (aref pencil-map cur-r) cur-c) false)
                        (setf (aref (aref wrong-map cur-r) cur-c) false)
                        (setf (aref (aref checked-map cur-r) cur-c) false))
                      (let* ((act (clue-for-cell cur-r cur-c cur-dir))
                             (cs (cells-of-clue act cur-dir))
                             (pos 0))
                        (dotimes (i (ps:chain cs length))
                          (when (and (= (aref (aref cs i) 0) cur-r)
                                     (= (aref (aref cs i) 1) cur-c))
                            (setf pos i)
                            (break)))
                        (when (> pos 0)
                          (let ((pt (aref cs (- pos 1))))
                            (setf cur-r (aref pt 0) cur-c (aref pt 1))
                            (when (not (aref (aref revealed-map cur-r) cur-c))
                              (setf (aref (aref grid cur-r) cur-c) "")
                              (setf (aref (aref pencil-map cur-r) cur-c) false)
                              (setf (aref (aref wrong-map cur-r) cur-c) false)
                              (setf (aref (aref checked-map cur-r) cur-c) false)))))))
                (save-progress)
                (refresh-board-ui))

              (defun step-arrow (dr dc)
                (when (or paused (not puz)) (return-from step-arrow nil))
                (let ((want-dir (if (/= dc 0) "across" "down")))
                  (if (/= cur-dir want-dir)
                      (setf cur-dir want-dir)
                      (let ((nr (+ cur-r dr))
                            (nc (+ cur-c dc))
                            (n (ps:chain puz size)))
                        (loop while (and (>= nr 0) (< nr n) (>= nc 0) (< nc n) (is-black nr nc))
                              do (incf nr dr) (incf nc dc))
                        (when (and (>= nr 0) (< nr n) (>= nc 0) (< nc n) (not (is-black nr nc)))
                          (setf cur-r nr cur-c nc)))))
                (refresh-board-ui))

              (defun check-cells (coords)
                (dotimes (i (ps:chain coords length))
                  (let* ((pt (aref coords i))
                         (r (aref pt 0)) (c (aref pt 1))
                         (val (aref (aref grid r) c)))
                    (when (and (not (is-black r c)) (> (ps:chain val length) 0))
                      (let ((want (ps:chain (aref (ps:chain puz solution) r) (char-at c))))
                        (if (= val want)
                            (setf (aref (aref checked-map r) c) true
                                  (aref (aref wrong-map r) c) false)
                            (setf (aref (aref wrong-map r) c) true
                                  (aref (aref checked-map r) c) false))))))
                (save-progress)
                (refresh-board-ui))

              (defun reveal-cells (coords)
                (setf used-assist true)
                (dotimes (i (ps:chain coords length))
                  (let* ((pt (aref coords i))
                         (r (aref pt 0)) (c (aref pt 1)))
                    (when (not (is-black r c))
                      (let ((want (ps:chain (aref (ps:chain puz solution) r) (char-at c))))
                        (setf (aref (aref grid r) c) want
                              (aref (aref pencil-map r) c) false
                              (aref (aref wrong-map r) c) false
                              (aref (aref checked-map r) c) false
                              (aref (aref revealed-map r) c) true)))))
                (save-progress)
                (refresh-board-ui)
                (check-win))

              (defun all-white-coords ()
                (let ((out (array)) (n (ps:chain puz size)))
                  (dotimes (r n)
                    (dotimes (c n)
                      (when (not (is-black r c))
                        (ps:chain out (push (array r c))))))
                  out))

              (defun clear-cells (coords)
                (dotimes (i (ps:chain coords length))
                  (let* ((pt (aref coords i))
                         (r (aref pt 0)) (c (aref pt 1)))
                    (when (not (is-black r c))
                      (setf (aref (aref grid r) c) ""
                            (aref (aref pencil-map r) c) false
                            (aref (aref wrong-map r) c) false
                            (aref (aref checked-map r) c) false
                            (aref (aref revealed-map r) c) false))))
                (setf solved false)
                (save-progress)
                (refresh-board-ui))

              (defun set-pencil (on)
                (setf pencil-mode (not (not on)))
                (let ((pb ($ "cv-pencil-btn"))
                      (mk ($ "cv-kbd-pencil")))
                  (when pb (ps:chain pb class-list (toggle "cv-btn-active" pencil-mode)))
                  (when mk (ps:chain mk class-list (toggle "cv-kbd-pencil-on" pencil-mode)))))

              (defun set-skin (name)
                (setf skin (if (or (= name "sepia") (= name "dark")) name "light"))
                (ls-set "cv_skin_v1" skin)
                (let ((root ($ "cv-root")))
                  (when root (ps:chain root (set-attribute "data-skin" skin))))
                (let ((btns (ps:chain document (query-selector-all ".cv-skin-btn"))))
                  (dotimes (i (ps:chain btns length))
                    (let ((b (aref btns i)))
                      (ps:chain b class-list
                                (toggle "cv-on" (= (ps:chain b (get-attribute "data-skin")) skin)))))))

              (defun set-paused (p)
                (when solved (return-from set-paused nil))
                (setf paused (not (not p)))
                (let ((ov ($ "cv-pause-overlay"))
                      (g ($ "cv-grid"))
                      (pb ($ "cv-pause-btn")))
                  (when ov (ps:chain ov class-list (toggle "cv-open" paused)))
                  (when g (ps:chain g class-list (toggle "cv-blurred" paused)))
                  (when pb (setf (ps:chain pb text-content) (if paused "▶" "⏸")))))

              (defun close-menus ()
                (let ((ms (ps:chain document (query-selector-all ".cv-menu-pop"))))
                  (dotimes (i (ps:chain ms length))
                    (ps:chain (aref ms i) class-list (remove "cv-open")))))

              (defun toggle-menu (id ev)
                (when ev (ps:chain ev (stop-propagation)))
                (let* ((el ($ id))
                       (was (and el (ps:chain el class-list (contains "cv-open")))))
                  (close-menus)
                  (when (and el (not was))
                    (ps:chain el class-list (add "cv-open")))))

              (defun open-solved-modal (st gold)
                (let ((m ($ "cv-solved-modal"))
                      (st-el ($ "cv-solved-star"))
                      (hd ($ "cv-solved-heading"))
                      (tm ($ "cv-solved-time"))
                      (sb ($ "cv-solved-sub"))
                      (s1 ($ "cv-stat-solved"))
                      (s2 ($ "cv-stat-gold"))
                      (s3 ($ "cv-stat-streak")))
                  (when st-el (setf (ps:chain st-el text-content) (if gold "★" "✓")))
                  (when hd (setf (ps:chain hd text-content)
                                 (if gold "Gold Star Solve!" "Puzzle Complete!")))
                  (when tm (setf (ps:chain tm text-content) (format-time elapsed)))
                  (when sb (setf (ps:chain sb text-content)
                                 (+ (ps:chain puz title) " · " (ps:chain puz size-label))))
                  (when s1 (setf (ps:chain s1 text-content) (+ "" (ps:chain st solved))))
                  (when s2 (setf (ps:chain s2 text-content) (+ "" (ps:chain st gold))))
                  (when s3 (setf (ps:chain s3 text-content) (+ "" (current-streak st))))
                  (when m (ps:chain m class-list (add "cv-open")))))

              ;; The address that opens the app afresh, and the query that address needs
              ;; kept, as [address, query].  The page itself is served at a /sessions/
              ;; address that lasts only as long as its session, so a link never names
              ;; it: in a Prompt Lab deployment the entry is /prompt-lab/d/<name> (the page
              ;; has d=<name> in its query), in a lab preview /prompt-lab/app?session=,
              ;; and served in-house it is the published /cruciverb.
              (defun app-entry ()
                (let ((q (ps:new (-u-r-l-search-params (ps:chain window location search))))
                      (o (ps:chain window location origin)))
                  (cond
                    ((ps:chain q (get "d"))
                     (let ((d (encode-u-r-i-component (ps:chain q (get "d")))))
                       (array (+ o "/prompt-lab/d/" d) (+ "d=" d))))
                    ((ps:chain q (get "session"))
                     (array (+ o "/prompt-lab/app")
                            (+ "session=" (encode-u-r-i-component (ps:chain q (get "session"))))))
                    (t
                     (array (+ o "/cruciverb")
                            (if (ps:chain q (get "backend"))
                                (+ "backend=" (encode-u-r-i-component (ps:chain q (get "backend"))))
                                ""))))))

              (defun build-share-url ()
                (let* ((entry (app-entry))
                       (base (+ (aref entry 0) "?"
                                (if (> (ps:chain (aref entry 1) length) 0) (+ (aref entry 1) "&") "")))
                       (q (+ "mode=" (encode-u-r-i-component (ps:chain puz mode))
                             "&theme=" (encode-u-r-i-component (ps:chain puz theme-id))
                             "&size=" (ps:chain puz size)
                             "&seed=" (ps:chain puz seed)
                             "&clues=" (encode-u-r-i-component (ps:chain puz clue-style)))))
                  ;; a daily names its day, so the link opens that day's puzzle
                  (when (and (ps:chain puz date) (> (ps:chain puz date length) 0))
                    (setf q (+ q "&date=" (encode-u-r-i-component (ps:chain puz date)))))
                  ;; a custom puzzle carries the words (and clues) it was woven from
                  (when (and (= (ps:chain puz mode) "custom") (ps:chain puz words))
                    (dotimes (i (ps:chain puz words length))
                      (let ((w (aref (ps:chain puz words) i)))
                        (setf q (+ q "&w" (+ i 1) "=" (encode-u-r-i-component (ps:chain w word))
                                   "&c" (+ i 1) "=" (encode-u-r-i-component (ps:chain w clue)))))))
                  (+ base q)))

              (defun copy-text (txt ok-msg)
                (if (and (ps:chain navigator clipboard)
                         (ps:chain navigator clipboard write-text))
                    (ps:chain navigator clipboard (write-text txt)
                              (then (lambda () (show-toast ok-msg))
                                    (lambda () (show-toast ok-msg))))
                    (show-toast ok-msg)))

              (defun download-ipuz ()
                (when (not puz) (return-from download-ipuz nil))
                (let* ((n (ps:chain puz size))
                       (p-rows (array))
                       (s-rows (array)))
                  (dotimes (r n)
                    (let ((pr (array)) (sr (array)))
                      (dotimes (c n)
                        (let ((ch (ps:chain (aref (ps:chain puz solution) r) (char-at c)))
                              (num (aref (aref (ps:chain puz numbers) r) c)))
                          (if (= ch "#")
                              (progn (ps:chain pr (push "#")) (ps:chain sr (push "#")))
                              (progn
                                (if (is-shaded r c)
                                    (ps:chain pr (push (ps:create :cell num :style (ps:create :shapebg "circle"))))
                                    (ps:chain pr (push num)))
                                (ps:chain sr (push ch))))))
                      (ps:chain p-rows (push pr))
                      (ps:chain s-rows (push sr))))
                  (let* ((ac (array)) (dn (array)))
                    (dotimes (i (ps:chain puz across length))
                      (let ((e (aref (ps:chain puz across) i)))
                        (ps:chain ac (push (array (ps:chain e num) (ps:chain e clue))))))
                    (dotimes (i (ps:chain puz down length))
                      (let ((e (aref (ps:chain puz down) i)))
                        (ps:chain dn (push (array (ps:chain e num) (ps:chain e clue))))))
                    (let* ((doc (ps:create :version "http://ipuz.org/v2"
                                           :kind (array "http://ipuz.org/crossword#1")
                                           :title (ps:chain puz title)
                                           :author "Cruciverb (Genworks International)"
                                           :copyright "AGPL-3.0-or-later"
                                           :notes (+ (ps:chain puz subtitle) " · Seed " (ps:chain puz seed))
                                           :dimensions (ps:create :width n :height n)
                                           :puzzle p-rows
                                           :solution s-rows
                                           :clues (ps:create "Across" ac "Down" dn)))
                           (blob (ps:new (-blob (array (ps:chain -j-s-o-n (stringify doc nil 2)))
                                                (ps:create :type "application/json"))))
                           (url (ps:chain -u-r-l (create-object-u-r-l blob)))
                           (a (ps:chain document (create-element "a"))))
                      (setf (ps:chain a href) url
                            (ps:chain a download) (+ "cruciverb-" (ps:chain puz id) ".ipuz"))
                      (ps:chain document body (append-child a))
                      (ps:chain a (click))
                      (ps:chain a (remove))
                      (set-timeout (lambda () (ps:chain -u-r-l (revoke-object-u-r-l url))) 1500)
                      (show-toast "Downloaded .ipuz puzzle file")))))

              (defun load-puzzle (next-puz)
                (when (not next-puz) (return-from load-puzzle nil))
                (when timer-id (clear-interval timer-id) (setf timer-id nil))
                (setf puz next-puz
                      timer-started false
                      paused false
                      solved false
                      used-assist false
                      autocheck false
                      elapsed 0
                      cur-dir "across")
                ;; Autocheck is an assist: a fresh puzzle starts without it, as it
                ;; starts without used-assist, so the Gold Star stays earnable.
                (let ((mk ($ "cv-auto-mark")))
                  (when mk (setf (ps:chain mk text-content) "OFF")))
                (let ((n (ps:chain puz size)))
                  (setf grid (array)
                        pencil-map (array)
                        checked-map (array)
                        wrong-map (array)
                        revealed-map (array))
                  (dotimes (r n)
                    (let ((gr (array)) (pr (array)) (cr (array)) (wr (array)) (rr (array)))
                      (dotimes (c n)
                        (ps:chain gr (push ""))
                        (ps:chain pr (push false))
                        (ps:chain cr (push false))
                        (ps:chain wr (push false))
                        (ps:chain rr (push false)))
                      (ps:chain grid (push gr))
                      (ps:chain pencil-map (push pr))
                      (ps:chain checked-map (push cr))
                      (ps:chain wrong-map (push wr))
                      (ps:chain revealed-map (push rr))))
                  (ps:try
                   (let ((saved-raw (ls-get (+ "cv_puz_" (ps:chain puz id)) "")))
                     (when (> (ps:chain saved-raw length) 0)
                       (let ((sv (ps:chain -j-s-o-n (parse saved-raw))))
                         (when (and (ps:chain sv grid) (= (ps:chain sv grid length) n))
                           (setf grid (ps:chain sv grid)
                                 pencil-map (or (ps:chain sv pencil) pencil-map)
                                 checked-map (or (ps:chain sv checked) checked-map)
                                 wrong-map (or (ps:chain sv wrong) wrong-map)
                                 revealed-map (or (ps:chain sv revealed) revealed-map)
                                 elapsed (or (ps:chain sv elapsed) 0)
                                 used-assist (not (not (ps:chain sv used-assist)))
                                 solved (not (not (ps:chain sv solved))))))))
                   (:catch (e) nil)))
                (if (> (ps:chain puz across length) 0)
                    (let ((e0 (aref (ps:chain puz across) 0)))
                      (setf cur-r (ps:chain e0 row) cur-c (ps:chain e0 col)))
                    (setf cur-r 0 cur-c 0))
                (let ((t-el ($ "cv-puz-title"))
                      (s-el ($ "cv-puz-sub"))
                      (sz-el ($ "cv-size-chip"))
                      (sd-el ($ "cv-seed-chip"))
                      (cs-el ($ "cv-clues-chip"))
                      (nt ($ "cv-notice"))
                      (nt-txt ($ "cv-notice-text")))
                  (when t-el (setf (ps:chain t-el text-content) (ps:chain puz title)))
                  (when s-el (setf (ps:chain s-el text-content) (ps:chain puz subtitle)))
                  (when sz-el (setf (ps:chain sz-el text-content) (ps:chain puz size-label)))
                  (when sd-el
                    (setf (ps:chain sd-el text-content)
                          (if (> (ps:chain puz date length) 0)
                              (+ "Daily · " (ps:chain puz date))
                              (+ "Seed #" (ps:chain puz seed)))))
                  (when cs-el
                    (setf (ps:chain cs-el text-content)
                          (if (= (ps:chain puz clue-style) "clever") "Clever Clues" "Standard Clues")))
                  (when (and nt nt-txt)
                    (if (and (ps:chain puz notice) (> (ps:chain puz notice length) 0))
                        (progn
                          (setf (ps:chain nt-txt text-content) (ps:chain puz notice))
                          (ps:chain nt class-list (add "cv-show")))
                        (ps:chain nt class-list (remove "cv-show")))))
                (set-paused false)
                (build-grid-dom)
                (render-clue-lists)
                (refresh-board-ui))

              (defun request-generate (req-obj)
                (let ((inp ($ (ps:lisp req-input-id)))
                      (btn ($ "cv-gen-submit"))
                      (cbtn ($ "cv-custom-submit")))
                  (when inp
                    (setf (ps:chain inp value) (ps:chain -j-s-o-n (stringify req-obj)))
                    (when btn (setf (ps:chain btn text-content) "Generating…"))
                    (when cbtn (setf (ps:chain cbtn text-content) "Weaving grid…"))
                    (ps:chain window (cv-trigger-server-gen)))))

              (defun check-server-payload ()
                (let ((el ($ "cv-server-payload")))
                  (when el
                    (let ((seq (ps:chain el (get-attribute "data-seq")))
                          (raw (ps:chain el text-content)))
                      (when (and seq (/= seq last-seq) raw (> (ps:chain raw length) 2))
                        (setf last-seq seq)
                        (ps:try
                         (let ((np (ps:chain -j-s-o-n (parse raw))))
                           (let ((gm ($ "cv-gen-modal"))
                                 (sm ($ "cv-solved-modal"))
                                 (btn ($ "cv-gen-submit"))
                                 (cbtn ($ "cv-custom-submit")))
                             (when gm (ps:chain gm class-list (remove "cv-open")))
                             (when sm (ps:chain sm class-list (remove "cv-open")))
                             (when btn (setf (ps:chain btn text-content) "Generate Puzzle"))
                             (when cbtn (setf (ps:chain cbtn text-content) "Weave Custom Crossword")))
                           (load-puzzle np)
                           (show-toast (+ "Loaded " (ps:chain np title) " (" (ps:chain np size-label) ")")))
                         (:catch (e) nil))
                        nil)))))

              (defun render-theme-picker ()
                (let ((grid-el ($ "cv-theme-grid")))
                  (when (or (not grid-el) (not boot)) (return-from render-theme-picker nil))
                  (setf (ps:chain grid-el inner-h-t-m-l) "")
                  (dotimes (i (ps:chain boot themes length))
                    (let* ((th (aref (ps:chain boot themes) i))
                           (card (ps:chain document (create-element "button")))
                           (tt (ps:chain document (create-element "div")))
                           (ts (ps:chain document (create-element "div"))))
                      (setf (ps:chain card type) "button"
                            (ps:chain card class-name)
                            (if (= (ps:chain th id) selected-theme)
                                "cv-pick-card cv-selected"
                                "cv-pick-card"))
                      (ps:chain card (set-attribute "data-tid" (ps:chain th id)))
                      (setf (ps:chain tt class-name) "cv-pick-card-title"
                            (ps:chain tt text-content) (+ (ps:chain th badge) " " (ps:chain th title)))
                      (setf (ps:chain ts class-name) "cv-pick-card-sub"
                            (ps:chain ts text-content) (ps:chain th subtitle))
                      (ps:chain card (append-child tt))
                      (ps:chain card (append-child ts))
                      ((lambda (tid)
                         (ps:chain card (add-event-listener
                                         "click"
                                         (lambda ()
                                           (setf selected-theme tid)
                                           (render-theme-picker)))))
                       (ps:chain th id))
                      (ps:chain grid-el (append-child card))))))

              (defun wire-events ()
                (ps:chain document (add-event-listener
                                    "keydown"
                                    (lambda (ev)
                                      (let* ((tag (and (ps:chain ev target) (ps:chain ev target tag-name)))
                                             (in-field (or (= tag "INPUT") (= tag "TEXTAREA") (= tag "SELECT"))))
                                        (cond
                                          ((= (ps:chain ev key) "Escape")
                                           (close-menus)
                                           (let ((gm ($ "cv-gen-modal")) (sm ($ "cv-solved-modal")))
                                             (when gm (ps:chain gm class-list (remove "cv-open")))
                                             (when sm (ps:chain sm class-list (remove "cv-open")))))
                                          ((or in-field
                                               (ps:chain ($ "cv-gen-modal") class-list (contains "cv-open"))
                                               (ps:chain ($ "cv-solved-modal") class-list (contains "cv-open"))
                                               (ps:chain ev ctrl-key)
                                               (ps:chain ev meta-key)
                                               (ps:chain ev alt-key))
                                           nil)
                                          (t
                                           (let ((k (ps:chain ev key)))
                                             (cond
                                            ((= k " ") (ps:chain ev (prevent-default))
                                             (setf cur-dir (if (= cur-dir "across") "down" "across"))
                                             (refresh-board-ui))
                                            ((= k "Backspace") (ps:chain ev (prevent-default)) (handle-backspace))
                                            ((= k "Delete") (ps:chain ev (prevent-default)) (handle-backspace))
                                            ((= k "ArrowRight") (ps:chain ev (prevent-default)) (step-arrow 0 1))
                                            ((= k "ArrowLeft") (ps:chain ev (prevent-default)) (step-arrow 0 -1))
                                            ((= k "ArrowDown") (ps:chain ev (prevent-default)) (step-arrow 1 0))
                                            ((= k "ArrowUp") (ps:chain ev (prevent-default)) (step-arrow -1 0))
                                            ((= k "Tab") (ps:chain ev (prevent-default))
                                             (find-next-clue (if (ps:chain ev shift-key) -1 1)))
                                            ((= k "Enter") (ps:chain ev (prevent-default)) (find-next-clue 1))
                                            ((= (ps:chain k length) 1)
                                             (let* ((u (ps:chain k (to-upper-case)))
                                                    (cc (ps:chain u (char-code-at 0))))
                                               (when (and (>= cc 65) (<= cc 90))
                                                 (ps:chain ev (prevent-default))
                                                 (type-letter u))))))))))))
                (ps:chain document (add-event-listener "click" (lambda () (close-menus))))
                (let ((pb ($ "cv-pause-btn"))
                      (rb ($ "cv-resume-btn"))
                      (pen ($ "cv-pencil-btn"))
                      (cb ($ "cv-check-btn"))
                      (rev ($ "cv-reveal-btn"))
                      (clr ($ "cv-clear-btn"))
                      (more ($ "cv-more-btn"))
                      (puz-btn ($ "cv-puzzles-btn")))
                  (when pb (ps:chain pb (add-event-listener "click" (lambda () (set-paused (not paused))))))
                  (when rb (ps:chain rb (add-event-listener "click" (lambda () (set-paused false)))))
                  (when pen (ps:chain pen (add-event-listener "click" (lambda () (set-pencil (not pencil-mode))))))
                  (when cb (ps:chain cb (add-event-listener "click" (lambda (e) (toggle-menu "cv-check-menu" e)))))
                  (when rev (ps:chain rev (add-event-listener "click" (lambda (e) (toggle-menu "cv-reveal-menu" e)))))
                  (when clr (ps:chain clr (add-event-listener "click" (lambda (e) (toggle-menu "cv-clear-menu" e)))))
                  (when more (ps:chain more (add-event-listener "click" (lambda (e) (toggle-menu "cv-more-menu" e)))))
                  (when puz-btn (ps:chain puz-btn (add-event-listener
                                                   "click"
                                                   (lambda ()
                                                     (close-menus)
                                                     (render-theme-picker)
                                                     (ps:chain ($ "cv-gen-modal") class-list (add "cv-open")))))))
                (ps:chain ($ "cv-chk-sq") (add-event-listener "click" (lambda () (check-cells (array (array cur-r cur-c))))))
                (ps:chain ($ "cv-chk-wd") (add-event-listener "click" (lambda () (check-cells (cells-of-clue (clue-for-cell cur-r cur-c cur-dir) cur-dir)))))
                (ps:chain ($ "cv-chk-all") (add-event-listener "click" (lambda () (check-cells (all-white-coords)))))
                (ps:chain ($ "cv-chk-auto") (add-event-listener
                                             "click"
                                             (lambda ()
                                               (setf autocheck (not autocheck))
                                               (when autocheck (setf used-assist true))
                                               (let ((mk ($ "cv-auto-mark")))
                                                 (when mk (setf (ps:chain mk text-content) (if autocheck "ON" "OFF"))))
                                               (update-timer-ui)
                                               (show-toast (if autocheck "Autocheck enabled" "Autocheck off")))))
                (ps:chain ($ "cv-rev-sq") (add-event-listener "click" (lambda () (reveal-cells (array (array cur-r cur-c))))))
                (ps:chain ($ "cv-rev-wd") (add-event-listener "click" (lambda () (reveal-cells (cells-of-clue (clue-for-cell cur-r cur-c cur-dir) cur-dir)))))
                (ps:chain ($ "cv-rev-all") (add-event-listener "click" (lambda () (reveal-cells (all-white-coords)))))
                (ps:chain ($ "cv-clr-wd") (add-event-listener "click" (lambda () (clear-cells (cells-of-clue (clue-for-cell cur-r cur-c cur-dir) cur-dir)))))
                (ps:chain ($ "cv-clr-all") (add-event-listener "click" (lambda () (clear-cells (all-white-coords)))))
                (ps:chain ($ "cv-tool-ipuz") (add-event-listener "click" (lambda () (download-ipuz))))
                (ps:chain ($ "cv-tool-print") (add-event-listener "click" (lambda () (ps:chain window (print)))))
                (ps:chain ($ "cv-tool-share") (add-event-listener "click" (lambda () (copy-text (build-share-url) "Share link copied!"))))
                (ps:chain ($ "cv-tool-mute") (add-event-listener
                                              "click"
                                              (lambda ()
                                                (setf muted (not muted))
                                                (ls-set "cv_muted_v1" (if muted "1" "0"))
                                                (setf (ps:chain ($ "cv-mute-mark") text-content) (if muted "OFF" "ON"))
                                                (show-toast (if muted "Sound muted" "Sound on")))))
                (ps:chain ($ "cv-tool-clues") (add-event-listener
                                               "click"
                                               (lambda ()
                                                 (ps:chain ($ "cv-clues-col") class-list (toggle "cv-mobile-clues-open")))))
                (let ((sbs (ps:chain document (query-selector-all ".cv-skin-btn"))))
                  (dotimes (i (ps:chain sbs length))
                    (let ((b (aref sbs i)))
                      (ps:chain b (add-event-listener "click" (lambda () (set-skin (ps:chain b (get-attribute "data-skin")))))))))
                (ps:chain ($ "cv-banner-body") (add-event-listener
                                                "click"
                                                (lambda ()
                                                  (setf cur-dir (if (= cur-dir "across") "down" "across"))
                                                  (refresh-board-ui))))
                (ps:chain ($ "cv-prev-clue") (add-event-listener "click" (lambda () (find-next-clue -1))))
                (ps:chain ($ "cv-next-clue") (add-event-listener "click" (lambda () (find-next-clue 1))))
                (let ((keys (ps:chain document (query-selector-all ".cv-kbd-key"))))
                  (dotimes (i (ps:chain keys length))
                    (let ((k (aref keys i)))
                      (ps:chain k (add-event-listener
                                   "click"
                                   (lambda ()
                                     (let ((val (ps:chain k (get-attribute "data-key"))))
                                       (cond
                                         ((= val "BACK") (handle-backspace))
                                         ((= val "PENCIL") (set-pencil (not pencil-mode)))
                                         ((= val "DIR")
                                          (setf cur-dir (if (= cur-dir "across") "down" "across"))
                                          (refresh-board-ui))
                                         (t (type-letter val))))))))))
                (ps:chain ($ "cv-notice-close") (add-event-listener "click" (lambda () (ps:chain ($ "cv-notice") class-list (remove "cv-show")))))
                (ps:chain ($ "cv-gen-close") (add-event-listener "click" (lambda () (ps:chain ($ "cv-gen-modal") class-list (remove "cv-open")))))
                (ps:chain ($ "cv-solved-close") (add-event-listener "click" (lambda () (ps:chain ($ "cv-solved-modal") class-list (remove "cv-open")))))
                (let ((tabs (ps:chain document (query-selector-all ".cv-tab"))))
                  (dotimes (i (ps:chain tabs length))
                    (let ((tb (aref tabs i)))
                      (ps:chain tb (add-event-listener
                                    "click"
                                    (lambda ()
                                      (let ((tid (ps:chain tb (get-attribute "data-tab"))))
                                        (dotimes (j (ps:chain tabs length))
                                          (ps:chain (aref tabs j) class-list
                                                    (toggle "cv-on" (= (ps:chain (aref tabs j) (get-attribute "data-tab")) tid))))
                                        (let ((ps-els (ps:chain document (query-selector-all ".cv-tab-panel"))))
                                          (dotimes (j (ps:chain ps-els length))
                                            (ps:chain (aref ps-els j) class-list
                                                      (toggle "cv-on" (= (ps:chain (aref ps-els j) id) tid))))))))))))
                (ps:chain ($ "cv-pick-daily-mini") (add-event-listener
                                                    "click"
                                                    (lambda ()
                                                      (ps:chain ($ "cv-gen-modal") class-list (remove "cv-open"))
                                                      (load-puzzle (ps:chain boot daily-mini))
                                                      (show-toast "Loaded Daily Mini (5×5)"))))
                (ps:chain ($ "cv-pick-daily-themed") (add-event-listener
                                                      "click"
                                                      (lambda ()
                                                        (ps:chain ($ "cv-gen-modal") class-list (remove "cv-open"))
                                                        (load-puzzle (ps:chain boot daily-themed))
                                                        (show-toast "Loaded Daily Themed (9×9)"))))
                (ps:chain ($ "cv-gen-submit") (add-event-listener
                                               "click"
                                               (lambda ()
                                                 (let* ((sz (parse-int (ps:chain ($ "cv-gen-size") value) 10))
                                                        (cs (ps:chain ($ "cv-gen-clues") value))
                                                        (raw-sd (ps:chain ($ "cv-gen-seed") value)))
                                                   ;; no seed typed: the server picks one, and
                                                   ;; may hand over a puzzle it made earlier
                                                   (request-generate
                                                    (if (and raw-sd (> (ps:chain raw-sd length) 0))
                                                        (ps:create :mode "themed"
                                                                   :theme selected-theme
                                                                   :size sz
                                                                   :clues cs
                                                                   :seed (parse-int raw-sd 10))
                                                        (ps:create :mode "themed"
                                                                   :theme selected-theme
                                                                   :size sz
                                                                   :clues cs
                                                                   :random t)))))))
                (ps:chain ($ "cv-custom-submit") (add-event-listener
                                                  "click"
                                                  (lambda ()
                                                    (let ((words (array))
                                                          (sz (parse-int (ps:chain ($ "cv-custom-size") value) 10))
                                                          (sd (+ 1 (ps:chain -math (floor (* (ps:chain -math (random)) 899999))))))
                                                      (dotimes (i 3)
                                                        (let ((w (ps:chain ($ (+ "cv-cw-" (+ i 1))) value))
                                                              (cl (ps:chain ($ (+ "cv-cc-" (+ i 1))) value)))
                                                          (when (and w (> (ps:chain w (trim) length) 0))
                                                            (ps:chain words (push (ps:create :word w :clue (or cl "")))))))
                                                      (if (= (ps:chain words length) 0)
                                                          (show-toast "Enter at least one theme word (3–11 letters)")
                                                          (request-generate (ps:create :mode "custom"
                                                                                       :size sz
                                                                                       :seed sd
                                                                                       :clues "standard"
                                                                                       :words words)))))))
                (ps:chain ($ "cv-solved-share") (add-event-listener
                                                 "click"
                                                 (lambda ()
                                                   (let* ((star (if used-assist "✓" "★"))
                                                          (tag (if (> (ps:chain puz date length) 0)
                                                                   (+ "Daily " (ps:chain puz date))
                                                                   (ps:chain puz title)))
                                                          (card (+ "Cruciverb " tag " (" (ps:chain puz size-label) ") " star " " (format-time elapsed) " — "
                                                                (aref (app-entry) 0))))
                                                     (copy-text card "Result card copied!")))))
                (ps:chain ($ "cv-solved-ipuz") (add-event-listener "click" (lambda () (download-ipuz))))
                (ps:chain ($ "cv-solved-another") (add-event-listener
                                                   "click"
                                                   (lambda ()
                                                     (ps:chain ($ "cv-solved-modal") class-list (remove "cv-open"))
                                                     (render-theme-picker)
                                                     (ps:chain ($ "cv-gen-modal") class-list (add "cv-open")))))
                (let ((host ($ "cv-payload-host")))
                  (when (and host (ps:chain window -mutation-observer))
                    (let ((obs (ps:new (-mutation-observer (lambda () (check-server-payload))))))
                      (ps:chain obs (observe host (ps:create child-list true subtree true attributes true))))))
                (set-interval check-server-payload 450))

              (defun init ()
                (setf muted (= (ls-get "cv_muted_v1" "0") "1"))
                (let ((mm ($ "cv-mute-mark")))
                  (when mm (setf (ps:chain mm text-content) (if muted "OFF" "ON"))))
                (set-skin (ls-get "cv_skin_v1" "light"))
                (let ((bs ($ "cv-bootstrap")))
                  (when bs
                    (ps:try (setf boot (ps:chain -j-s-o-n (parse (ps:chain bs text-content))))
                         (:catch (e) nil))))
                (wire-events)
                (when boot
                  (let ((d-el ($ "cv-masthead-date")))
                    (when d-el (setf (ps:chain d-el text-content) (+ "Daily Edition · " (ps:chain boot today)))))
                  (load-puzzle (ps:chain boot daily-themed))
                  (ps:try
                   (let ((sp (ps:new (-u-r-l-search-params (ps:chain window location search)))))
                     (let ((qm (ps:chain sp (get "mode")))
                           (qt (ps:chain sp (get "theme")))
                           (qs (ps:chain sp (get "size")))
                           (qsd (ps:chain sp (get "seed")))
                           (qc (ps:chain sp (get "clues")))
                           (qd (ps:chain sp (get "date")))
                           (qw (array)))
                       (dotimes (i 3)
                         (let ((w (ps:chain sp (get (+ "w" (+ i 1))))))
                           (when (and w (> (ps:chain w length) 0))
                             (ps:chain qw (push (ps:create :word w
                                                           :clue (or (ps:chain sp (get (+ "c" (+ i 1)))) "")))))))
                       (cond
                         ((and (= qm "daily") (or (not qd) (= qd (ps:chain boot today))))
                          (when (= qs "5")
                            (load-puzzle (ps:chain boot daily-mini))))
                         ((= qm "daily")
                          (request-generate (ps:create :mode "daily"
                                                       :size (if qs (parse-int qs 10) 9)
                                                       :date qd)))
                         ((and (= qm "custom") (> (ps:chain qw length) 0))
                          (request-generate (ps:create :mode "custom"
                                                       :size (if qs (parse-int qs 10) 9)
                                                       :seed (if qsd (parse-int qsd 10) 42)
                                                       :clues (or qc "standard")
                                                       :words qw)))
                         ((or qt qsd)
                          (request-generate (ps:create :mode (or qm "themed")
                                                       :theme (or qt "lisp")
                                                       :size (if qs (parse-int qs 10) 9)
                                                       :seed (if qsd (parse-int qsd 10) 42)
                                                       :clues (or qc "standard")))))))
                   (:catch (e) nil)))
                (setf (ps:chain window -c-v)
                      (ps:create get-state (lambda ()
                                             (ps:create id (and puz (ps:chain puz id))
                                                        title (and puz (ps:chain puz title))
                                                        size (and puz (ps:chain puz size))
                                                        solution (and puz (ps:chain puz solution))
                                                        dir cur-dir r cur-r c cur-c
                                                        pencil pencil-mode autocheck autocheck
                                                        solved solved skin skin elapsed elapsed
                                                        used-assist used-assist))
                                 load-daily-mini (lambda () (when boot (load-puzzle (ps:chain boot daily-mini))))
                                 load-daily-themed (lambda () (when boot (load-puzzle (ps:chain boot daily-themed))))
                                 set-skin set-skin
                                 request-generate request-generate
                                 type-letter type-letter)))

              (if (= (ps:chain document ready-state) "loading")
                  (ps:chain document (add-event-listener "DOMContentLoaded" init))
                  (init))))))
    (format nil "(function(){
window.cvTriggerServerGen=function(){var event={target:document.body,preventDefault:function(){},stopPropagation:function(){}};~a};
~a
})();" gen-call body)))
