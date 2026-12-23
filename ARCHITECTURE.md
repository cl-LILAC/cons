# CONS · design direction

A dungeon should give you a reason to invent a spell. Try a new situation in a playable room before widening the language. The first question for the display is whether someone can read two casts of the same expression on the same beat and see whose spark went where.

## One run, several views

Load portable Common Lisp into SBCL. The Generix application can live in the desktop image. A standalone terminal can run the same game without a window system. A browser build makes a room easy to share. Keep one owner of a run in process. Revisit a server if two people need to attach at once or the game needs to keep running after a client exits.

The following ASDF systems describe the intended boundaries as the game grows.

| System | Responsibility |
| --- | --- |
| `cons/core` | Floors, actors, time, perception, the checked spell language and its evaluator |
| `cons/session` | Own the run, translate commands into turns, expose observations, previews and versioned saves |
| `cons/tty` | Terminal input and text |
| `cons/generix` | Generix controls, monospace dungeon, GLisp light and motion |
| `cons/tests` | Scenarios, seeded replays and headless players |

A client should be able to ask the following questions in Lisp. These forms sketch the future interface.

```lisp
(observe session)
(preview session '(:cast :target 17 :spell (do (push target) (spark target))))
(submit session '(:move :east))
```

A command identifies the action and target. The client owns key bindings, pointer coordinates and uncommitted edits. Preview resolves the same command against the same starting state and discards the result. Include the seed, rules version and random state where needed to replay a run. Store saves as versioned game data, independent of the executable image. Player expressions are bounded data in a separate language. They never reach the host reader or evaluator.

## An ASCII map

Treat the terminal as the reference for what each square says. A body covers a rune, which covers the floor. All three clients use the same printable character selected by `cell-character`. A graphical client can show a second layer through a status mark or `describe-cell`. For example, H5 in The dry crossing reads `W Witch / * rune / . floor`.

Keep the pitch and silhouettes fixed. Light can travel across the ink of a channel of tildes, a lamp can color nearby wall characters and a hit can scatter sparks across the map. Preserve the shape of each character through the brightest part of a spell. Check a new effect in motion and at rest, then turn it off and play the same turn.

## Two clocks

**Turns** advance on actions. The rules decide what can be seen, heard or inferred by each observer, including in previews. Record which caster, invocation and subexpression caused a visible effect. Preserve the affected cells at resolution time. A wet body might move or die before the display sees the result.

**Light** runs on a separate clock. A flicker, ripple, hover, slow frame or new frontend must leave the next turn unchanged. The monospace glyphs should carry the game with all motion and lighting disabled. The player can inspect a spark to find its source, then follow a form to see its consequences.

## Where the study stops

The study has loadable systems for the rules (`cons/core`), portable scene projection (`cons/scene`), shaders and render graph (`cons/light`) and native window (`cons/generix`). The cellar is fully visible and deterministic. Its existing `new-game`, `act` and `describe-room` functions are enough for this experiment. Keep the study separate from the installed desktop. Broader perception rules, a durable session format and the first connected run can follow once this room feels right.
