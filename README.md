# CONS · The ASCII cellar

A one-room roguelike in Common Lisp. Steal the gold `*` and leave by the stairs `>`. Both enemies can survive. Time passes only when you act.

[Play the ASCII study](https://cachyos-chungus2.tail1bffd0.ts.net:8712/artifacts/generix--cons-glisp) · [Switchyard preview](https://cachyos-chungus2.tail1bffd0.ts.net:8712/#artifacts/generix--cons-glisp) · [Original sprite study](https://cachyos-chungus2.tail1bffd0.ts.net:8712/artifacts/generix--cons-cellar) · [Design direction](ARCHITECTURE.md)

## Try the opening exchange

Start with **Undertow** ready. Hold **Space** or click **Preview**. Press **]** twice or select the cyan `@ (spark target)`. The troll was pushed from F5 into the water at G5. Follow the current across fifteen connected tiles to the witch. Now select the rose `W (spark target)`. The witch spoke the same words and hit a single dry tile. Release Space or click **Return**. Try **4** for Backwash, or swap the two forms in the editor. The same words now leave a very different room.

| Mark | Meaning |
|---|---|
| `@`, `T`, `W` | You, troll, witch |
| `#`, `.`, `~`, `=` | Wall, floor, water, copper |
| `*`, `>` | The golden rune and the stairs |
| Amber brackets, blue underline | Aimed body, wet body |
| Cyan or rose trace | Your spell or the witch’s |
| Ring, diamond, arrow | Spark origin, hit, shove |

**F** cycles Live, Still and Plain. In Plain, the same 15 × 9 characters carry the room on their own. Point at a square to read what is underneath a body. In The dry crossing, for example, the witch stands on the rune. Look for the small gold mark at H5.

**[** and **]** step between effects. In Generix, right-click a tile to inspect the last exchange. In the browser, point at a hit or tap a trace to isolate the expression. Spell editing, aim and movement all use the same underlying rules across the three layouts.

## Native Generix study

In a prepared checkout on a Wayland desktop, launch the isolated window from this directory.

```sh
./study-game
```

This runs SBCL with a private home and runtime directory inside `build/`. Closing the game ends the nested desktop. Nothing is installed. Use **E** to edit, **Esc** to leave the editor and **Enter** to cast. **7** and **8** select the two repeated spells once learned. The browser column below also covers the native keys for movement, targeting, spell selection, scrolls, rewriting, waiting, walking, retrying and choosing another layout.

For a fresh checkout on a Generix development machine, run `tools/prepare-study` first. It copies the revisions in `tools/revisions` from local Git into separate directories in `build/deps/`, builds GLisp’s EGL shim and reuses the workstation’s Generix font and wlroots shims. Run preparation again when the pins change. Older snapshots stay in place. Set `CONS_SOURCES` to the directory containing those repositories if they are outside `~/Repos/cl-lilac`. GLisp `49f0eeb` includes the batched render graph and the corrected shader literal printer.

Packaged desktop terminals export source paths for their own generation. The launcher keeps the study’s sources paired with its EGL library. For a deliberate override, use `CONS_GLISP_DIR`, `CONS_GLISP_EGL_LIB`, `CONS_GENERIX_DIR` or `CONS_CL_SIDE2_DIR`. The EGL library defaults to `build/libglisp_egl.so` under the chosen GLisp directory.

The graphical study needs SBCL, a C compiler, Make, EGL and GLES 3 plus the Generix runtime dependencies. Lisp builds the map font in memory. Only the web proof needs FFmpeg with WebP support. The terminal needs only SBCL.

```sh
~/.local/bin/agent-heavy ./tools/prepare-study
~/.local/bin/agent-heavy ./study-game --smoke
~/.local/bin/agent-heavy ./study-game --benchmark
```

The smoke test uses an isolated headless compositor, drives both the native widgets and keyboard, checks idle allocation and captures real windows under `build/native*.png`. The benchmark samples 180 frames after 30 warmups for each of two scenes. It includes synchronous BGRA readback, excluding the compositor and UI. The interactive renderer caps presentation at 30 Hz.

## Terminal and browser controls

On a machine with SBCL, run the following from this directory. No Lisp packages, live desktop, network or build step are needed.

```sh
./play
```

Try **p 3** and **p 4** in the terminal, pressing any key after each preview to return. In the browser, hold **Space** to preview, release it, then press **Swap** and preview again. Look for the copper under the witch. The other two arrangements of this room give the same spell different consequences.

| Action | Terminal | Browser |
|---|---|---|
| Walk or bump an enemy | WASD or arrows | Same, or the pad |
| Switch target | T | T or select the enemy |
| Pick a prepared spell | 1–6 cast immediately | 1–6 select, Enter casts |
| Preview | P then a move or spell key | Hold Space or tap Preview |
| Write a spell | Start with ( and finish with Enter | Edit the incantation directly |
| Cast prepared spell | Space | Enter, or Ctrl+Enter while editing |
| Burn the scroll or learn its word | B or L | B or L |
| Use a learned repeat | 7 double push, 8 double spark, or type | x2 Twice wraps the current spell |
| Rewrite an unfinished chant | R | R |
| Wait for mana | Period | Period or Wait |
| Walk to the next objective in a cleared room | G | G or Walk |
| Retry or change layout | X or N | X or N, or the room menu |
| Help | ? | ? or Field notes |

Use `./play --line` for a plain transcript. Enter one command or spell per line. Type `q` to quit. A reload or retry starts a new run. There is no save file.

## What to try

The troll bites or moves every other beat. The witch announces a spell, releases it, listens for something to rewrite, then recovers. A rewrite replaces each `target` with `self` in that one pending spell. Longer spells give your opponents time to act. You speak three words per beat. Your effects resolve before the opponents on the last beat.

Walking and bumping restore one mana. Waiting restores two. A push costs one and sends its victim one step away from the caster. A collision hurts for one. A spark costs three and deals two damage to a dry body or five to a wet one. Water, copper and wet bodies conduct in four directions. Blink costs two and takes you to an unoccupied place. A test sees fresh world state. You need enough mana for the costliest branch and pay for the effects that actually fire.

```lisp
(if (linked? self target)
    (push target)
    (spark target))

(let ((p (at target)))
  (do (push target)
      (blink p)))
```

Studying the scroll unlocks `twice` for this run. You can learn it even if you already know how to type the word. The following expression asks the question again after the first effect.

```lisp
(twice (if (wet? target) (spark target) (push target)))
```

For the first playtest, notice what made you change an expression, whether an enemy edit was understandable, and whether burning the scroll ever felt worth giving up the word.

## At the REPL

```lisp
(load "cellar.lisp")
(defparameter *room* (cons.cellar:new-game))
(defparameter *future* (cons.cellar:act *room* "(do (push target) (spark target))"))
(getf *future* :events)
(cons.cellar:describe-room *room*)
(cons.cellar:plan-spell "(twice (push target))" t)
```

`act` returns a new state and leaves the argument alone. The clients preview by discarding the result. Commands, costs, outcomes and enemy turns live in `src/`. The spell reader accepts lists and names, checks both arms of conditionals and bounds input length, nesting, nodes, words and effect costs. It never passes a player spell to the host reader or evaluator. Personal definitions, true names, a campaign, networking and packaging for the installed desktop remain open.

## Where to look

The small ASDF systems in `cons.asd` load the portable rules, scene projection, EGL renderer and native client independently. `cons/core` has no graphics dependency. The terminal still loads the rules directly.

Each event starts with the original four fields, followed by an optional cause. `(id caster path form)` records the event index of this invocation, the speaker, the path in the released expression, and the resolved subform. Path indices include the operator at index zero. Two visits to the same form through `twice` have separate IDs. A changed target is visible in the released form.

`src/scene.lisp` turns these facts into three 15 × 9 texture pages. One carries two ASCII bytes per square for the floor and visible character, plus flags for aim, wet feet, the rune and a chant. Two carry the speakers’ traces. The map never re-evaluates a spell to decide where to draw lightning. `study/shaders.lisp` paints the light at 240 × 144 and the letters at 960 × 576. The 12 × 16 strikes in `study/type.lisp` use the character code as the atlas address. The viewport is 24 columns by 12 rows with the room centered. The dim characters outside the boundary are decorative. A smaller browser crops only those margins. The screen clock animates the light, embers, currents and spell traces independently of turns.

## Verification and optional web build

```sh
./check
~/.local/bin/agent-heavy ./check --web
~/.local/bin/agent-heavy python3 tests/play.py
~/.local/bin/agent-heavy tests/wayland
```

The first command uses only SBCL. After study preparation, the web build uses curl, tar, sha256sum, Python 3 and Node. It fetches a pinned JSCL source archive on first use, verifies its digest and compiles the same rules and projection. It compares every replay state and every byte of each scene, including individual spell traces, across runtimes. Dynamic JavaScript compilation stays disabled.

The build writes a single offline `previews/index.html` with the actual GLisp shader output. Run the native smoke test before packing to include a desktop screenshot in **Field notes → Inside Generix**. The last two commands run Firefox in disposable profiles. The first forces the 2D fallback, which combines static GLisp lighting with live characters and traces. The second launches the real game from a private Wayland session with conflicting desktop paths, closes it and compares WebGL 2 frames to EGL. The proof checks the strokes of all 135 squares against the CPU character masks. The unlit WebGL frame must agree exactly. The lit comparisons include both speakers together and each spark in isolation.

The browser edition includes the [JSCL runtime](https://github.com/jscl-project/jscl/tree/228857f4552a404a203407778dee1308efa84314). Its license and matching source archive are embedded under **Field notes → About the build**. The SBCL game has no dependency on JSCL.
