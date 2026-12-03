# Cruciverb

A themed crossword puzzle generator and editorial player built in pure Common Lisp, Gendl, GWL, and Parenscript for [The Games Room](https://genworks.com/games-room/).

- **100% free, open source, and ad-free** (AGPL-3.0-or-later).
- **Zero external runtime assets** — compiles into a single self-contained Prompt Lab handover (`< 1 MB`).
- **Real pure-CL CSP crossword solver** with pre-indexed bitmask intersection (word sets as integers: `logand` to narrow, `logcount` to measure), MRV + forward checking, 180-degree rotational symmetry, 100% checked squares, single connected component, zero duplicate answers, and reproducible integer seeds.  A Classic 11×11 takes well under a second.
- **Ready-made puzzles**: a new themed puzzle asked for without a seed comes from a small pool (two per theme and size, each with the seed it was made from, so its share link builds it again), refilled after the reply by one short-lived thread, which also makes tomorrow's dailies the day before.
- **12 curated theme packs** (*Lisp & Logic*, *Space & Cosmos*, *Music & Jazz*, *Architecture & Craft*, *Coffeehouse & Tea*, *The Games Room*, *Great Lakes & Michigan*, *Botany & Gardens*, *Cinema & Stage*, *Nautical & Sea*, *Culinary Classics*, and *Literature & Ink*) with Standard and Clever clue variants, plus **Custom Theme Mode** (weave 1–3 of your own words directly into a live solvable crossword).
- **Three grid formats**: Daily Mini (`5x5`), Daily Themed Midi (`9x9`), and Classic (`11x11`), deterministic by UTC date with zero database.
- **Editorial player UI**: Light newsprint, Parlor Sepia, and Dark themes; Space direction toggle; smart advance & Backspace step-back; Pencil mode; pausable timer with Gold Star tracking; Check / Autocheck red slashes; Reveal corner dog-ear markers; `.ipuz` v2 download; print-ready newspaper stylesheet; shareable links (a daily opens its own day, a custom puzzle its own words); and a custom mobile QWERTY keyboard (`<= 768px`).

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

Verifies all 12 themes across all 3 grid sizes (36 puzzles) against every structural invariant and a generous generation-time bound, deterministic daily generation, grids pinned from before the solver's domains became integers (and the candidate sampler against its bit-vector original), clue variants, the pool of ready puzzles (by hand and on its own thread), custom theme weaving and sanitization, share-link requests, the server's puzzle payload, `.ipuz` v2 JSON export, handover admission, and live HTTP 200 rendering.  `ci/cold-load.lisp` runs it on a cold Gendl image, as the pipeline does.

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

## The Games Room card

The table illustration and entry for The Games Room page are in [docs/games-room-card.md](docs/games-room-card.md).

## License

Copyright (c) 2026 Genworks International.
Licensed under the GNU Affero General Public License v3.0 or later (`AGPL-3.0-or-later`). See [LICENSE](LICENSE).
