# A card for The Games Room

A table illustration and entry for The Games Room page, the list of game
tables drawn top-down, in the house's walnut `#2b190d`, cream `#fbf6ec` and
brass `#8a6522` like the tables already there.  It belongs to the page that
lists the games, not to this app; it is kept here so the app and its card
travel together.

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
