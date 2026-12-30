# Seance

A terminal emulator for macOS and Linux in Common Lisp (SBCL) on libghostty-vt, extended from the
inside like Emacs. It's a personal app, edited by hand and with an LLM. `README.md`
says what each file holds ("Where things are"); keep that table true.

## Check your work

- `scripts/test.sh` runs the tests that don't need a window, in a few seconds. Add a
  `check` to `tests/tests.lisp` for what you change.
- `./seance` opens the real window. Set `XDG_CONFIG_HOME` to an empty folder to leave
  the person's own `~/.config/seance/init.lisp` out of it. The Slynk port it prints
  lets you evaluate Lisp in it; `(screenshot)` saves a picture in the home folder.
- `scripts/build.sh --no-notarize` builds the app. Check it too after changing
  `paths.lisp`, `app.lisp`, `main.lisp` or how files load. Without the flag it sends
  the app to Apple.
- Raising `:version` in `seance.asd` on `main` cuts a release: GitHub builds and publishes it,
  and `update-seance` installs it on the person's computers. Do that only when they ask for one.

## Rules

- **One package, `seance`.** `init.lisp` is in it too, so it can replace anything.
  Don't split it or add exports. The exception is `sdl`, which holds only SDL3's C
  functions, so that code that calls them directly stands out.
- **Everything can be replaced while it runs.** Call functions by name, not through
  saved function objects. Use `defvar` or `defparameter` for settings, `defcommand`
  for anything a person would run, and a hook where others will want to join in.
- **The lock.** libghostty-vt isn't thread-safe. The frame loop holds `*lock*`, and
  commands take it. Other code that touches a terminal from another thread needs
  `with-lock`.
- **Draw only on the main thread**, inside the frame loop. Drawing from Sly's
  thread hangs or crashes. Set a variable or use `*frame-hook*` instead.
- **Seance only draws when something happens.** Keys, output and `with-lock` from another
  thread are seen to. Whatever else changes what's on screen, or moves, calls `redraw`.
- **`*terminal*` is the current terminal**, like Emacs' current buffer. Don't keep
  state about one shell in a global; put a slot on `terminal`.
- **`*window*` is the current window.** What belongs to one window goes in a
  `define-window-variable`, which `select-window` swaps. Use `with-window` or
  `in-every-window` for others, and don't call them inside a `let` of such a variable.
- **Open, close and raise windows only in the frame loop**, through `run-in-frame-loop`.
- **SDL stays behind `window.lisp`.** Only `window.lisp`, `events.lisp` and `fonts.lisp`
  call `sdl:` functions. If the rest of Seance needs something new from SDL, declare it in
  `sdl.lisp` and give it a plain function in `window.lisp`.
- **What only one system has goes in `mac.lisp` or `linux.lisp`**, under the same name in
  both where the rest of Seance calls it. Elsewhere use `#+darwin` only for a value or two.
- A new file goes in `seance.asd`, above `bindings`. `restore-functions` reads that
  list, so loading a file twice has to be harmless.
- Leave `vendor/cl-libghostty` unmodified.

## Style

Plain words and whole names (`columns`, not `cols`). Every file opens with a comment
saying what it's for. Lines stay under about 95 characters.

**Docs are part of the work.** Help shows docstrings to the people who build on Seance, so
every command, function, macro and variable gets a full one, written by hand:

- The first line is a sentence that makes sense by itself. Lists show only that.
- After an empty line: what it acts on, what the arguments or values mean, what it returns,
  what happens in unusual cases, and which other names are involved, in capitals.
- Check each claim against the code, and update the docstring when the code changes.
- A command also has a `(:label "Close other panes")` before its docstring, for which-key: a few
  words, a capital, no period. Never make labels or docs from names.

- A slot gets a phrase that ends with a period: `:documentation` in a `defclass`, and
  `document-slots` after a `defstruct`.

`find-undocumented` lists what's missing, and the tests fail for any name without docs.
