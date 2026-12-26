# CONS · The ASCII cellar

A one-room roguelike in Common Lisp. Steal the gold `*` and leave by the stairs `>`. Both enemies can survive. Time passes only when you act. Part of [LILAC](https://github.com/cl-LILAC).

See [ARCHITECTURE.md](ARCHITECTURE.md) for the design direction.

![CONS in Generix previewing Undertow with cyan and rose spark traces arcing across water and copper](docs/screenshots/cellar-preview.png)

## Quick start

### Terminal (SBCL only)

No Lisp packages, desktop, network, or build step are needed:

```sh
./play
```

Try **p 3** and **p 4** in the terminal, pressing any key after each preview to return. Use `./play --line` for a plain line-oriented transcript (`q` to quit). Reloading or retrying starts a fresh run; there is no save file.

### Native Generix study

In a prepared checkout on a Wayland desktop, launch the isolated window from this directory:

```sh
./study-game
```

This runs SBCL with a private home and runtime directory inside `build/`. Closing the game ends the nested desktop; nothing is installed.

For a fresh checkout on a Generix development machine, run `tools/prepare-study` first. It copies the pinned revisions in `tools/revisions` from sibling LILAC Git checkouts (`glisp`, `generix`, `cl-side2`) into `build/deps/`, builds GLisp's EGL shim, and reuses Generix's font and wlroots shims. Set `CONS_SOURCES` to the directory containing those repositories if they live outside the default path. To override individual dependencies directly, use `CONS_GLISP_DIR`, `CONS_GLISP_EGL_LIB`, `CONS_GENERIX_DIR`, or `CONS_CL_SIDE2_DIR`.

The graphical study needs SBCL, a C compiler, Make, EGL, and GLES 3 plus the Generix runtime libraries. Lisp builds the map font in memory.

## Try the opening exchange

Start with **Undertow** ready. Hold **Space** or click **Preview**. Press **]** twice or select the cyan `@ (spark target)`. The troll was pushed from F5 into the water at G5; follow the current across fifteen connected tiles to the witch. Now select the rose `W (spark target)`: the witch spoke the same words and hit a single dry tile. Release **Space** or click **Return**. Try **4** for Backwash, or swap the two forms in the Grimoire (`E`). The same words now leave a very different room.

| Mark | Meaning |
|---|---|
| `@`, `T`, `W` | You, troll, witch |
| `#`, `.`, `~`, `=` | Wall, floor, water, copper |
| `*`, `>` | The golden rune and the stairs |
| Amber brackets, blue underline | Aimed body, wet body |
| Cyan or rose trace | Your spell or the witch's |
| Ring, diamond, arrow | Spark origin, hit, shove |

**F** cycles **Live**, **Still**, and **Plain**. In Plain, the 15 × 9 characters carry the room on their own. Point at a square to read what lies underneath a body (in *The dry crossing*, the witch stands on the rune at H5). **[** and **]** step between effects; right-click a tile in Generix to inspect the last exchange.

## How it plays & spell examples

The troll bites or moves every other beat. The witch announces a spell, releases it, listens for something to rewrite, then recovers. A rewrite replaces each `target` with `self` in that one pending spell. Longer spells give opponents time to act: you speak three words per beat, and your effects resolve before opponents on the last beat.

Walking and bumping restore 1 mana; waiting restores 2. A `push` costs 1 and shoves its victim one step away (collisions deal 1 damage). A `spark` costs 3 and deals 2 damage to a dry body or 5 to a wet one; water, copper, and wet bodies conduct in four directions. `blink` costs 2 and moves you to an unoccupied square. Conditionals see fresh world state: you need enough mana for the costliest branch, and pay only for effects that fire.

```lisp
(if (linked? self target)
    (push target)
    (spark target))

(let ((p (at target)))
  (do (push target)
      (blink p)))
```

Studying the scroll (`L`) unlocks `twice` for the current run. The expression below re-evaluates its condition after the first effect:

```lisp
(twice (if (wet? target) (spark target) (push target)))
```

![Grimoire and structural S-expression spell-bench in Generix](docs/screenshots/grimoire.png)

## Controls

| Action | Terminal | Native / Browser |
|---|---|---|
| Walk or bump an enemy | `WASD` or arrows | Same, or directional pad |
| Switch target | `T` | `T` or select the enemy |
| Pick a prepared spell | `1`–`6` cast immediately | `1`–`6` select (`7`/`8` learned repeats), `Enter` casts |
| Preview | `P` then move or spell key | Hold `Space` or tap Preview |
| Write or edit a spell | Start with `(` and press `Enter` | `E` to open Grimoire / editor (`Esc` leaves) |
| Cast prepared spell | `Space` | `Enter`, or `Ctrl+Enter` while editing |
| Burn scroll or learn its word | `B` or `L` | `B` or `L` |
| Use a learned repeat | `7` double push, `8` double spark, or type | `7`/`8` or `x2 Twice` wrapper |
| Rewrite an unfinished chant | `R` | `R` |
| Wait for mana | `.` | `.` or Wait |
| Walk to next objective (cleared room) | `G` | `G` or Walk |
| Step between trace effects | — | `[` and `]` |
| Cycle lighting (`Live`/`Still`/`Plain`) | — | `F` |
| Retry or change layout | `X` or `N` | `X` or `N` |
| Help | `?` | `?` or Field notes |

## At the REPL & architecture

```lisp
(load "cellar.lisp")
(defparameter *room* (cons.cellar:new-game))
(defparameter *future* (cons.cellar:act *room* "(do (push target) (spark target))"))
(getf *future* :events)
(cons.cellar:describe-room *room*)
(cons.cellar:plan-spell "(twice (push target))" t)
```

`act` returns a new state without mutating its argument, so clients preview simply by discarding the result. The spell reader accepts lists and symbols, validates both arms of conditionals, and bounds length, nesting, nodes, words, and effect costs — player spells never reach the host Lisp reader or evaluator.

The ASDF systems in `cons.asd` separate portable rules (`cons/core`, no graphics dependency), scene projection (`cons/scene`), EGL shaders (`cons/light`), and the native Generix client (`cons/generix`). `src/scene.lisp` projects events and their `(id caster path form)` causes into three 15 × 9 texture pages — one for floor/actor glyphs and flags, and two for each speaker's traces — so the renderer never re-evaluates a spell to draw lightning. `study/shaders.lisp` paints lighting at 240 × 144 and 12 × 16 glyph strikes (`study/type.lisp`) at 960 × 576.

## Verification & optional web build

```sh
./check                      # Rules and session tests (SBCL only)
./tools/prepare-study        # Snapshot pinned GLisp/Generix/cl-side2 deps into build/deps/
./study-game --smoke         # Headless compositor smoke test, idle alloc gate & build/native*.png
./study-game --benchmark     # 180-frame EGL render benchmark (incl. BGRA readback)
./check --web                # Cross-compile rules to JSCL, verify replay parity & build previews/index.html
python3 tests/play.py        # Disposable Firefox 2D-fallback check
tests/wayland                # Isolated Wayland WebGL 2 vs EGL pixel-parity proof
```

After study preparation, `./check --web` uses `curl`, `tar`, `sha256sum`, Python 3, Node, and FFmpeg (WebP) to fetch and verify a pinned [JSCL runtime](https://github.com/jscl-project/jscl/tree/228857f4552a404a203407778dee1308efa84314), compile the same rules and scene projection, verify byte-for-byte replay and scene parity across runtimes (with dynamic JS compilation disabled), and pack a single offline `previews/index.html`. The SBCL game itself has no dependency on JSCL.
