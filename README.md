# CONS · The flooded cellar

A one-room roguelike in Common Lisp. Steal the golden λ and leave by the stairs. Both enemies can survive. Time passes only when you act.

[Play in a browser](https://cachyos-chungus2.tail1bffd0.ts.net:8712/artifacts/generix--cons-cellar) or [open the private Switchyard preview](https://cachyos-chungus2.tail1bffd0.ts.net:8712/#artifacts/generix--cons-cellar).

## First run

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
| Use a learned repeat | 7 double push, 8 double spark, or type | × Twice wraps the current spell |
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

`act` returns a new state and leaves the argument alone. The clients preview by discarding the result. Commands, costs, outcomes and enemy turns live in `src/`. The spell reader accepts lists and names, checks both arms of conditionals and bounds input length, nesting, nodes, words and effect costs. It never passes a player spell to the host reader or evaluator. Personal definitions, true names, a campaign, networking and desktop integration remain open.

## Verification and optional web build

```sh
./check
./check --web
python3 tests/play.py
```

The first command uses only SBCL. The second also uses curl, tar, sha256sum, Python 3 and Node to build a single offline `previews/index.html`. It downloads a pinned JSCL source archive on first use, verifies its digest, compiles the same Lisp and compares deterministic replays across runtimes with dynamic JavaScript compilation disabled. The optional third command exercises the finished page using an isolated headless Firefox and saves captures in `build/`. On the shared Generix machines use the workspace memory guard for the web build and Firefox checks.

The browser edition includes the [JSCL runtime](https://github.com/jscl-project/jscl/tree/228857f4552a404a203407778dee1308efa84314). Its license and matching source archive are embedded under **Field notes → About the build**. The SBCL game has no dependency on JSCL.
