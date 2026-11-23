# Program Preview

A DrRacket plugin that renders a concert program in a pane on the right
of the editor. Write the program on the left, press **Render**, read it
on the right — scores, section colors, and all.

## Install

```bash
raco pkg install --link /Users/jared.gentner/git/tonart-compositions/drracket-program-preview
```

Restart DrRacket. The pane is hidden until you turn it on:
**View → Show Program Preview** (`⇧⌘P`).

To pick up code changes to the plugin itself, `raco make tool.rkt` and
restart DrRacket.

## Using it

Open any module that provides a scribble `doc` — which is what
`#lang scribble/manual` gives you — and press **Render**. For this repo
that means the `.scrbl` files: `compositions/porchfest2026/program-treble.scrbl`,
`compositions/random/bum-program.scrbl`, `compositions/scribble/demo.scrbl`.

A `program.rkt` that only defines an art object has no `doc`, so the pane
says so rather than guessing which document you meant.

| control | what it does |
|---|---|
| **Render** | build the preview now |
| **Auto** | rebuild whenever the source has been quiet for ~1.5 s |
| **− / +** | zoom the preview (relayout only, no rebuild) |

Drag the divider to resize. The position and the shown/hidden state are
remembered across sessions.

**Auto is off by default on purpose.** Every render re-runs the whole
document, which means lilypond runs again — around 8–10 s for these
programs. It is genuinely live, just not instant.

Unsaved edits are previewed too: a dirty buffer is written to a
temporary sibling file, so relative `require`s and `define-runtime-path`
still resolve. A clean buffer renders the real file and so reuses its
`compiled/` cache.

## How it works

```
 definitions text ──► extract.rkt (subprocess) ──► display list ──► layout.rkt ──► text%
                          │
                          ├─ dynamic-require the module, take `doc`
                          └─ scribble-preview.rkt: render% subclass
```

**Rendering happens in a subprocess.** Expanding one of these documents
shells out to lilypond, runs sandboxed `@examples` evaluators, and takes
seconds. None of that should be able to wedge or crash the IDE, and a
document that prints to stdout — lilypond does — must not be able to
corrupt the pane.

**`scribble-preview.rkt` subclasses scribble's own `render%`** rather
than walking the `part` structs by hand. The base renderer runs the real
traverse / collect / resolve passes, so `delayed-element`s, cross
references, and `@examples` output arrive already resolved. It emits a
"display list": a plain s-expression of headings, styled text runs, and
images that survives a `write`/`read` round trip between the processes.
The grammar is documented at the top of that file.

What survives the trip:

- section structure, with heading depth from the section number
- bold / italic / tt, and `Rkt*` code colors matching scribble's HTML
- the lilypond PNGs, by absolute path
- `convertible?` values converted to PNG bytes and embedded inline —
  this is what makes the 2htdp dude figures in `bum-program.scrbl` show up
- `bg` / `fg` section colors, read out of the CSS that
  `compositions/scribble/scribble.rkt`'s `bg-section-style` emits

**`layout.rkt` draws the display list into a `text%`**, which gives
scrolling, wrapping, selection, and copy for free. Two things it does not
give: paragraph alignment, so centering measures the line and inserts a
zero-height spacer snip of the exact leftover width; and full-width
backgrounds, so colored sections are painted as bands in `on-paint`
behind the text rather than as a `change-style` background, which would
color only the glyphs and look like highlighter pen.

Because the display list is cached, resizing and zooming re-run layout
only — the document is not rebuilt.

**`tool.rkt`** inserts the pane by overriding
`get-definitions/interactions-panel-parent`, the documented hook for
adding containers to the DrRacket frame — Check Syntax's error report and
the debugger's stack view go in the same way. It slips a
`panel:horizontal-dragable%` in between and returns its left child.

## Notes

- `racket` and `lilypond` are found explicitly, not via `PATH`: DrRacket
  launched from Finder inherits a bare environment with neither Homebrew
  nor `/usr/local` on it. `preview-panel.rkt` adds the usual suspects
  before spawning.
- Centering only applies to content that fits on one line. Once the
  `text%` wraps, a leading spacer would indent just the first line, so
  wrapped headings stay left-aligned.
