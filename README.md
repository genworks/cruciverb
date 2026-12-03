# Cruciverb

A themed crossword puzzle generator and editorial player built in pure Common Lisp, Gendl, GWL, and Parenscript for [The Games Room](https://genworks.com/games-room/).

- **100% free, open source, and ad-free** (AGPL-3.0-or-later).
- **Zero external runtime assets** — compiles into a single self-contained Prompt Studio handover (`< 1 MB`).
- **Real pure-CL CSP crossword solver** with pre-indexed bitmask intersection, MRV + forward checking, 180-degree rotational symmetry, 100% checked squares, single connected component, zero duplicate answers, and reproducible integer seeds.
- **12 curated theme packs** (*Lisp & Logic*, *Space & Cosmos*, *Music & Jazz*, *Architecture & Craft*, *Coffeehouse & Tea*, *The Games Room*, *Great Lakes & Michigan*, *Botany & Gardens*, *Cinema & Stage*, *Nautical & Sea*, *Culinary Classics*, and *Literature & Ink*) with Standard and Clever clue variants, plus **Custom Theme Mode** (weave 1–3 of your own words directly into a live solvable crossword).
- **Three grid formats**: Daily Mini (`5x5`), Daily Themed Midi (`9x9`), and Classic (`11x11`), deterministic by UTC date with zero database.
- **Editorial player UI**: Light newsprint, Parlor Sepia, and Dark themes; Space direction toggle; smart advance & Backspace step-back; Pencil mode; pausable timer with Gold Star tracking; Check / Autocheck red slashes; Reveal corner dog-ear markers; `.ipuz` v2 download; print-ready newspaper stylesheet; shareable seed links; and a custom mobile QWERTY keyboard (`<= 768px`).

## Loading and Running Locally

```lisp
(load "load.lisp")
```

This compiles and loads the `:cruciverb` ASDF system and publishes the application at `/cruciverb`.

## Running the Automated Test Suite

```lisp
(load "tests.lisp")
(cruciverb-tests:run-all)
```

Verifies all 12 themes across all 3 grid sizes (36 puzzles) against every structural invariant and latency budget, deterministic daily generation, clue variants, custom theme weaving and sanitization, `.ipuz` v2 JSON export, handover admission, and live HTTP 200 rendering.

## Building and Admitting the Single-File Handover

```lisp
(load "build/handover.lisp")
(cruciverb-build:write-handover "/tmp/cruciverb-handover.lisp")

(load "admit.lisp")
(cruciverb-admit:check "/tmp/cruciverb-handover.lisp")
;; => (:ADMITTED T :WARNINGS NIL)
```

## Regenerating the ASDF System File

Never hand-edit `cruciverb.asd`. Update the `.sexp` metadata files and regenerate via:

```lisp
(gdl:cl-lite "./" :create-asd-file? t)
```

## Integrating into The Games Room (`dot-com`)

Below is a ready-to-paste table illustration and entry for `source/game-tables.lisp` (styled in walnut `#2b190d`, cream `#fbf6ec`, and brass `#8a6522` to match the existing top-down game tables):

```lisp
(defparameter *crossword-table-svg*
  "<svg viewBox='0 0 240 160' width='240' height='160' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'>
  <rect x='0' y='0' width='240' height='160' rx='10' fill='#2b190d'/>
  <rect x='6' y='6' width='228' height='148' rx='7' fill='none' stroke='#8a6522' stroke-width='1.5' opacity='0.75'/>
  <g transform='translate(58,18)'>
    <rect x='-6' y='-6' width='136' height='136' rx='4' fill='#fbf6ec' stroke='#8a6522' stroke-width='1.5'/>
    <g stroke='#2b190d' stroke-width='1'>
      <rect x='0' y='0' width='24' height='24' fill='#2b190d'/>
      <rect x='24' y='0' width='24' height='24' fill='#fbf6ec'/>
      <rect x='48' y='0' width='24' height='24' fill='#fbf6ec'/>
      <rect x='72' y='0' width='24' height='24' fill='#fbf6ec'/>
      <rect x='96' y='0' width='24' height='24' fill='#fbf6ec'/>
      <rect x='0' y='24' width='24' height='24' fill='#f3e3bd'/>
      <rect x='24' y='24' width='24' height='24' fill='#f3e3bd'/>
      <rect x='48' y='24' width='24' height='24' fill='#f3e3bd'/>
      <rect x='72' y='24' width='24' height='24' fill='#f3e3bd'/>
      <rect x='96' y='24' width='24' height='24' fill='#f3e3bd'/>
      <rect x='0' y='48' width='24' height='24' fill='#fbf6ec'/>
      <rect x='24' y='48' width='24' height='24' fill='#fbf6ec'/>
      <rect x='48' y='48' width='24' height='24' fill='#f7da56'/>
      <rect x='72' y='48' width='24' height='24' fill='#fbf6ec'/>
      <rect x='96' y='48' width='24' height='24' fill='#fbf6ec'/>
      <rect x='0' y='72' width='24' height='24' fill='#fbf6ec'/>
      <rect x='24' y='72' width='24' height='24' fill='#fbf6ec'/>
      <rect x='48' y='72' width='24' height='24' fill='#fbf6ec'/>
      <rect x='72' y='72' width='24' height='24' fill='#fbf6ec'/>
      <rect x='96' y='72' width='24' height='24' fill='#fbf6ec'/>
      <rect x='0' y='96' width='24' height='24' fill='#fbf6ec'/>
      <rect x='24' y='96' width='24' height='24' fill='#fbf6ec'/>
      <rect x='48' y='96' width='24' height='24' fill='#fbf6ec'/>
      <rect x='72' y='96' width='24' height='24' fill='#fbf6ec'/>
      <rect x='96' y='96' width='24' height='24' fill='#2b190d'/>
    </g>
    <g font-family='Georgia, serif' font-weight='700' font-size='14' fill='#2b190d' text-anchor='middle'>
      <text x='12' y='41'>C</text><text x='36' y='41'>L</text><text x='60' y='41'>U</text><text x='84' y='41'>E</text><text x='108' y='41'>S</text>
      <text x='60' y='17'>S</text><text x='60' y='65'>N</text><text x='60' y='89'>I</text><text x='60' y='113'>T</text>
    </g>
    <g font-family='Georgia, serif' font-size='6' fill='#6d5034'>
      <text x='27' y='7'>1</text><text x='51' y='7'>2</text><text x='75' y='7'>3</text><text x='99' y='7'>4</text>
      <text x='3' y='31'>5</text><text x='3' y='55'>6</text><text x='3' y='79'>7</text><text x='3' y='103'>8</text>
    </g>
  </g>
  <g transform='translate(198,28) rotate(18)'>
    <rect x='0' y='0' width='7' height='86' rx='2' fill='#c89b3c' stroke='#2b190d' stroke-width='0.9'/>
    <polygon points='0,86 7,86 3.5,98' fill='#e8d5b2' stroke='#2b190d' stroke-width='0.8'/>
    <polygon points='2.2,93 4.8,93 3.5,98' fill='#2b190d'/>
    <rect x='0' y='-7' width='7' height='7' rx='1.5' fill='#b85a4a' stroke='#2b190d' stroke-width='0.8'/>
  </g>
</svg>")

;; Add to *game-tables*:
(:id "cruciverb"
 :title "Cruciverb"
 :subtitle "Daily & Themed Crosswords"
 :url "https://crossword.gen.works/"
 :cta "Solve a puzzle"
 :blurb "Daily Mini and Themed crosswords generated live in Common Lisp, twelve curated theme packs, custom word weaving, pencil mode, and .ipuz export."
 :svg *crossword-table-svg*)
```

## License

Copyright (c) 2026 Genworks International.
Licensed under the GNU Affero General Public License v3.0 or later (`AGPL-3.0-or-later`). See [LICENSE](LICENSE).
