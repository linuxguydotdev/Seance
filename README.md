# Seance

A terminal emulator you extend from the inside, the way you extend Emacs. It's
written in Common Lisp, and `init.lisp` is written in the same language, in the
same package, with the same functions. libghostty-vt works out what the screen
looks like. Everything else (the shell connection, drawing, keys, commands) is
Lisp you can replace while the terminal runs.

It's a prototype. It needs SBCL, Quicklisp, SDL3 and SDL3_ttf, on an Apple Silicon Mac
(`brew install sbcl sdl3 sdl3_ttf`) or on Linux, below.

## Run it

From source, in another terminal (not inside Emacs, because macOS only allows
windows on a program's main thread):

```
./seance
```

Or build the app, below. Close either with Cmd-Q, or Ctrl-Shift-Q on Linux, or by typing `exit` in the last shell.

Your configuration is `~/.config/seance/init.lisp`, for both. Seance makes it from
the `init.lisp` in this folder the first time it starts, and Cmd-, or `M-SPC c e` opens it.

## Build the app

```
scripts/build.sh
```

This makes `build/Seance.app` and a zip of it to share. It's signed with your
Developer ID and notarized by Apple, so it opens on other Macs without a warning.
Set `SEANCE_NOTARY_PROFILE` to the name of your `notarytool` keychain profile first.
The app holds SBCL and the libraries, so those Macs don't need Homebrew. They do need Apple
Silicon, and macOS 11 or later. Homebrew's SBCL and SDL3 are made for the macOS they're
installed on, so the app has others. The first build compiles SBCL and libghostty-vt, which
takes a few minutes, and downloads SDL3. `scripts/mac-parts.sh` does that, and says which
versions.

`--install` also copies it to `/Applications`. `--no-notarize` skips Apple, which
takes seconds instead of minutes. The version number is in `seance.asd`, the name
and bundle identifier are at the top of the script, and the icon is in `assets/`.

## Updates

New versions are [releases at GitHub](https://github.com/linuxguydotdev/Seance/releases). To
get the latest one on a Mac, run `update-seance` from Option-X, or press `M-SPC q u`. Seance
never looks for updates by itself.

If there's a newer one, it's downloaded while you carry on, and takes the app's place when you
quit. `restart-seance`, or `M-SPC q r`, does that at once and opens Seance again. An update has
to be signed by the same team as the app you have, so one that you built with `--no-notarize`
and your own Developer ID can be updated too.

Which one is newer goes by the time of the commit it was built from, so it doesn't matter
who built the app you have.

### Cutting a release

Raise `:version` in `seance.asd` and push that to `main`. GitHub then builds that commit, signs
and notarizes it, and publishes it. Other commits aren't built. `.github/workflows/app.yml`
does this, and says which secrets it needs.

If GitHub has no Mac free, `scripts/publish.sh` builds what's on `main` on your own Mac and
publishes that. It needs `gh`, and `SEANCE_NOTARY_PROFILE` as above. When GitHub gets around to
the same version, its build replaces yours in the release. Macs that already have yours don't
download it again, since it's the same Seance.

## Linux

It runs on Wayland and X11, on x86-64 and ARM. Install SBCL, SDL3, SDL3_ttf, fontconfig, a
monospace font, a C compiler, libffi's headers, curl and xdg-utils. On Debian or Ubuntu:

```
sudo apt install sbcl libsdl3-0 libsdl3-ttf-0 fontconfig fonts-dejavu-core gcc \
                 libffi-dev pkg-config curl xdg-utils
```

SDL3 3.2 is enough. Quicklisp comes from [its own site](https://www.quicklisp.org/beta/).
Then `./seance` starts it from source. The first time, that builds libghostty-vt, for which it
downloads Zig. If you have version 1 of it already, name the file in `LIBGHOSTTY_VT` instead. To make an app of it:

```
scripts/build-linux.sh --install
```

That installs it in `~/.local`, with an entry for the desktop's menu. Without `--install` it
only makes the folder `build/seance` and an archive of it. SDL3 isn't in there, so a computer
it's copied to needs `libsdl3-0` and `libsdl3-ttf-0`.

Starting the app again opens another window of the one that's running.

It uses the fonts fontconfig has for `monospace`, and opens files with the `emacsclient` on
your `PATH`, or else `xdg-open`. Selecting text also copies it for the middle mouse button, in
any program. `(setf *middle-button-pastes* nil)` turns that off.

## Keys

In key names `s-` is Cmd, `C-` is Ctrl and `M-` is Option, or Alt on Linux, like in Emacs. Keys
that aren't in this table go to the shell.

The keys with Cmd are only on the Mac. Linux has these instead, and the leader key has the rest:

| Key on Linux | Does |
|---|---|
| Ctrl-Shift-C, Ctrl-Shift-V | Copy, paste |
| Ctrl-Shift-N, Ctrl-Shift-T | New window, new tab |
| Ctrl-Shift-W | End this shell and close its pane |
| Ctrl-Shift-Q | Close Seance |
| Ctrl-+, Ctrl-- | Bigger, smaller text |
| Shift-Page Up, Shift-Page Down, Shift-End | Scroll, and go back to the prompt |

The others are the same on both. This is the Mac's list:

| Key | Does |
|---|---|
| Option-X | Run a command by name. Type to filter, arrows to choose. |
| Option-: | Evaluate Lisp inside the terminal. Up arrow brings back earlier lines. |
| Option-H | Help: the keys after it are below |
| Cmd-, and Cmd-R | Open `init.lisp`, and load it again |
| Cmd-C, Cmd-V | Copy (drag to select), paste |
| Cmd-= , Cmd-- | Bigger, smaller text |
| Cmd-Up, Cmd-Down | Scroll (the wheel works too) |
| Cmd-K | Clear |
| Cmd-O | Open the last web address on screen (from `init.lisp`) |
| Cmd-J then L | Run `ls -la` (from `init.lisp`) |

### The leader key

Option-Space, written `M-SPC`, comes before the rest of the commands, like Space in Doom
Emacs. Press it, let go, and then type one of these:

| Keys | Do |
|---|---|
| B then B, K, N, P, R | Switch, end, next, previous, rename buffer |
| B then Shift-N | New buffer |
| W then V, S | Split to the right, or down |
| W then H, J, K, L | Go to the pane on the left, below, above, on the right |
| W then W, C, O, = | Next pane, close this pane, close the others, make them the same size |
| Tab then N, D, R | New tab, close tab, rename tab |
| Tab then 1 to 9, ], [ | Go to that tab, the next, the previous |
| O then F, O | New window, next window |
| T then =, - | Bigger, smaller text |
| T then U, D, B, K | Scroll up, down, to the bottom, clear |
| C then E, R | Open `init.lisp`, and load it again |
| Q then F | Close this window |
| H and a letter | Help, as after Option-H |
| : and ; | Run a command by name, evaluate Lisp |
| Q then Q | Close Seance |
| Q then U, R | Get the latest Seance, and restart into it |

If another app has Option-Space, as GNOME and KDE do with Alt-Space, choose another key in `init.lisp`, and add your own:

```lisp
(use-leader-key "M-m")
(define-key *leader-map* "o l" 'open-link)
```

To start a group of your own, say what it's for. Option-H B shows that next to the key, and
so does the `which-key` plugin:

```lisp
(define-prefix *leader-map* "g" "Git")
(define-keys *leader-map*
  "g s" 'git-status                     ; commands of yours
  "g c" 'git-commit)
```

A key can also run any expression, without a command for it. It's evaluated each time you
press the key, and `:description` says what it's for:

```lisp
(define-keys *leader-map*
  "g g" (send-string (format nil "git status~%")) :description "Git status"
  "g l" (send-string (format nil "git log~%")))
```

The lists of keys show only the description, or the expression if there's none. Option-H K
shows both. A command has its name and docstring there. Since `define-keys` doesn't evaluate a call until the key is pressed, use `define-key`
if a call has to work out what to bind: `(define-key map "w" (key-binding *leader-map* "w"))`.

`define-prefix` works on any keymap, so `(define-prefix *global-map* "s-j" "Mine")` describes
the keys after Cmd-J. Use it on a group that's already there to change its description.

## Buffers, panes, tabs and windows

A **buffer** is a shell and its screen. It runs until its shell ends, whether or not you
can see it. A **pane** shows one buffer, like a window in Emacs, and you split a pane to
get another. A **tab** is an arrangement of panes, and a **window** has tabs. Closing a pane or a tab leaves its
buffers running, and Cmd-B gets them back.

| Key | Does |
|---|---|
| Cmd-B | Switch this pane to another buffer. Type part of its name, program or folder. Return alone goes to the last one. |
| Cmd-Left, Cmd-Right | Previous, next buffer in this pane |
| Cmd-N | New window |
| Cmd-` | Next window |
| Cmd-W | End this shell and close its pane. It asks first if a program is running. |
| Cmd-D, Cmd-Shift-D | Split to the right, or down, with a new shell |
| Cmd-Shift-W | Close this pane, but keep its shell |
| Cmd-Shift-Return | Close the tab's other panes, but keep their shells |
| Cmd-Option-arrows | Go to the pane in that direction |
| Cmd-], Cmd-[ | Next, previous pane |
| Cmd-T | New tab |
| Cmd-1 to Cmd-9 | Go to that tab |
| Cmd-Shift-], Cmd-Shift-[ | Next, previous tab |

Click a pane or a tab to go there, and drag the line between two panes to resize them.
Option-X also has `new-buffer`, for a new shell in this pane, and `rename-buffer`, `rename-tab`,
`close-tab` and `balance-panes`.

When a shell ends, its panes close, and so does a window that has none left. The last pane
of the last window shows another buffer instead, and when there are none left, Seance
quits. A shell has one size, so a buffer that's in two panes or windows is as big as the
smaller one, and both scroll together.

All windows belong to one Seance. They share its buffers, so Cmd-B can show any of them in
any window, and also your settings, the keys, and what you change with Option-: or from
Emacs. Each has its own tabs, panes, prompt and help. Cmd-Q quits all of it.

Closing a window ends the shells in it, except those that another window also shows. It asks
first if a program is running. You can still read what was in them: Cmd-B lists the last 20
as "ended". Closing the last window quits. To change that, put these in `init.lisp`:

```lisp
(setf *close-window-ends-shells* nil)   ; keep them running, and get them back with Cmd-B
(setf *quit-with-last-window* nil)      ; the Dock icon, or starting it again, opens a window
(setf *ended-buffers* 50)
```

### Scrollback

Each buffer keeps about 10,000 lines to scroll back to. To change that, for open buffers too:

```lisp
(setf *scrollback-lines* 50000)
```

A buffer only takes memory for the lines it has: about 1 KB each at 120 columns, and up to 4 KB
at 250 columns if every word has its own color. Closing the buffer gives it back.

## Help

Option-H and then one of these, the letters Emacs has after C-h:

| Key | Does |
|---|---|
| F, V, X | Read about a function, a variable or a command |
| O | Read about anything that has a name, types included |
| A | Search names and documentation |
| K, C | Read what the next key does, or just say it in the bottom bar |
| B | List every key, and what the ones that others follow are for |
| E | Read earlier messages and errors |
| ? | List these keys, and the ones that work while help is open |

Help comes from the running Lisp, so it has what your `init.lisp` and plugins define,
with the docstrings you give them, and variables show their value now. It also covers
libghostty-vt (`vt:`) and Common Lisp. While it's open, it covers every pane, Q or Cmd-W closes it, S opens the source
in your editor and Cmd-C copies the text. The shell keeps running underneath.

To have help on another key, such as Cmd-H, put this in `init.lisp`:

```lisp
(define-key *global-map* "s-h" *help-keys*)
(define-key *global-map* "M-h" nil)     ; so Option-H goes to the shell
```

macOS uses Cmd-H to hide an app, and it does in Seance too while nothing is bound to it. That
goes for every key in the menu bar: Cmd-H, Cmd-Option-H, Cmd-M, Cmd-W, Cmd-Q and
Ctrl-Cmd-F. A key you bind is Seance's, and one you unbind is macOS's again, at once. Cmd-` isn't
in the menu bar, but if you unbind it, macOS switches windows with it. Keys that macOS handles
before any app sees them, such as Cmd-Tab and Cmd-Space, can't be bound.

Files open with the command in `*editor*`, which you can set in `init.lisp`:

```lisp
(setf *editor* '("/opt/homebrew/bin/emacsclient" "-n"))           ; what it is on a Mac
(setf *editor* '("/usr/local/bin/code" "-g" "{file}:{line}"))     ; VS Code
```

Give the program's folder too, because an app doesn't have your shell's `PATH`. Without
`{file}`, `+LINE` and the file go at the end. If `emacsclient` finds an Emacs that has no
window, Seance adds `-c` to get one. If the command fails, `*fallback-editor*` is used,
which is macOS's text editor, or `xdg-open`.

The app opens the source it was built from if that's on this Mac. If not, it opens its
own copy, which is read-only: put your changes in `init.lisp`.

## Change it while it runs

**From the terminal itself.** Press Option-: and type one of these:

```lisp
(setf *cursor-color* '(120 255 160))
(defun mode-line () (format nil "~A | ~D messages" (terminal-title *terminal*) (length *messages*)))
(defcommand hello () (:label "Say hi") "Greet you." (message "Hello from Lisp"))
(define-key *global-map* "s-y" 'hello)
```

The second one replaces the function that writes the bottom bar. After the last
two, Cmd-Y works, and `hello` is in the Option-X list.

**From Emacs.** With the terminal running, `M-x sly-connect`, host `127.0.0.1`,
port `4005`. If something else has that port, Seance takes the next one and says so in
the bottom bar when it starts. It uses `start-slynk` from your `~/.sbclrc`.
The app has no server of its own, so without that function there is none.
Open `src/draw.lisp`, find `draw-cursor`, and make the cursor a thin bar by changing its first `*cell-width*` to `2`:

```lisp
(draw-rectangle (column-x column) (row-y row) 2 *cell-height* *cursor-color*)
```

Put point in the function and press `C-c C-c`. The cursor changes at once.

**For good.** Put it in your `init.lisp`, which has more examples to uncomment.

**If you break something**, the error shows in the bottom bar and the terminal
carries on. Option-X `restore-functions` loads the originals again. To get errors in
Sly's debugger instead, evaluate `(setf *debug-on-error* t)`; the window freezes
until you pick a restart.

## Building blocks

| To | Use |
|---|---|
| Type into the shell | `(send-string (format nil "ls~%"))` |
| Read the screen | `(screen-text)`, `(row-text 0)`, `(terminal-cursor *terminal*)`, `(terminal-title *terminal*)` |
| Say something | `(message "~D files" 3)` |
| Ask for a line of text | `(ask "Name: " (lambda (name) ...))` |
| Make a command and bind it | `defcommand`, `define-key`, or `define-keys` for several, with `*global-map*` or `*leader-map*` |
| Bind a key to any expression | `(define-keys *leader-map* "g g" (send-string "git ") :description "Git")` |
| Say something else about one key | `(define-keys *leader-map* "m" 'only-pane :description "Maximize")` |
| Write docs for a command | its `:label` and docstring, explained under "Writing docs" |
| Say what a group of keys is for | `(define-prefix *leader-map* "g" "Git")`, `keymap-description` |
| Open things | `(split-pane :right)`, `(open-tab)`, `(open-terminal)`, `(new-buffer)`, `(new-window)` |
| Find and show a buffer | `(show-terminal (buffer-named "logs"))`, `*terminals*`, `*tabs*`, `*pane*` |
| Use a shell that isn't current | `(let ((*terminal* (buffer-named "logs"))) (send-string ...))` |
| Make a buffer of text, without a shell | `(open-terminal :shell nil :name "notes")`, then `feed-terminal` |
| Load a plugin | `(use-plugin :which-key)`, explained below |
| Wrap a function | `(advise 'draw-cursor 'label (lambda (original) ...))`, `unadvise` |
| Use another window | `*windows*`, `(with-window window ...)`, `(in-every-window ...)`, `(window-value window '*tab*)` |
| Open or close one | `(new-window)`, `(new-window (buffer-named "logs"))`, `(close-window)` |
| Draw again, now or later | `(redraw)`, `(redraw 0.5)`, explained under "Drawing" |
| Run code on events | `(add-hook *frame-hook* 'f)`, `*output-hook*`, `*startup-hook*`, `*close-hook*` |
| Show a page of text | `(show-help (format nil "Title~2%  Text"))` |
| Draw | `draw-text`, `draw-rectangle`, `column-x`, `row-y` (in the current pane) |

Commands are safe to call from Emacs. Wrap anything else that touches the terminal
from there in `(with-lock ...)`, because libghostty-vt isn't thread-safe.

## Writing docs

Everything in Seance says what it's for, and people write that: nothing is made up from names.
A command has two pieces:

```lisp
(defcommand maximize-pane (&optional (pane *pane*))
  (:label "Maximize")
  "Close every pane in the tab except one.

PANE is the one to keep, and it's the current one if you leave it out. What's in the
others keeps running, and SWITCH-BUFFER brings it back."
  (select-pane pane)
  (only-pane))
```

- **The label** is what which-key shows for the command's keys: a few words, with a capital and
  without a period. `:description` in `define-keys` says something else on one key, and
  `(setf (command-label 'only-pane) "Maximize")` changes the label of a command that isn't yours.
- **The docstring** is for help. Its first line is a sentence that makes sense by itself, because
  Option-X shows only that. After an empty line comes the rest: what the command acts on, what
  its arguments mean, what happens in unusual cases, and which functions, variables and hooks are
  involved. Names of those are in capitals.

Functions, macros and variables have a docstring too. Help adds the rest by itself: how to call
it, its keys or its value, where it's defined, and its source.

You can leave docs out while you're trying something. Which-key then shows the command's name in
a dimmer color, and help says "Not documented". `find-undocumented`, from Option-X, lists what
still needs a label or a docstring, in Seance, `init.lisp` and plugins, and Return opens its
source. In a plugin's tests, `(undocumented)` returns the same as a list.

A slot of a `defclass` has its `:documentation`. For a `defstruct`, which has no place for that,
use `document-slots`. Both show in help, for the type and for the function that reads the slot.

If a plugin has keymaps of its own, it adds them to `*help-keymaps*`, so that help lists the
keys of its commands.

## Fonts

Name a font family in `init.lisp`, or point at a font file:

```lisp
(setf *font* "Menlo")                                  ; a family
(setf *font* "JetBrains Mono Light")                   ; one style of it
(setf *font* "~/Fonts/Mine-Regular.ttf")               ; a file
```

On a Mac the short name that some fonts have works too, such as `MonaspiceRn NFM` for
MonaspiceRn Nerd Font Mono.

`search-fonts`, from Option-X, lists the families that are installed. Type part of a name, or
`fixed` for the ones where all characters have the same width, which a terminal needs. Return
uses the one you chose until you quit, and says what to put in `init.lisp` to keep it. The
numbers after a family are the weights it has.

Bold and italic text use those styles of the same family. If it has several weights, choose
one for each, as a number from 100 to 900 or a name such as `:light` or `:semi-bold`. A family
that doesn't have it uses its closest one:

```lisp
(setf *font-weight* :light)
(setf *bold-weight* 600)
(setf *italic-weight* 300)                             ; bold italic has *bold-weight*
```

They can also be from another family, and you can say where to look for characters that the
font doesn't have:

```lisp
(setf *bold-font* "Menlo")                             ; its bold style, or a file
(setf *italic-font* "Victor Mono")
(setf *fallback-fonts* '("Apple Symbols" "Arial Unicode MS"))
```

If a font isn't there, the bottom bar says so, and Seance uses its default one.

Programs choose between the styles with the usual SGR codes: 1 for bold, 3 for italic, and both
for bold italic. The others work too: faint, underlined (also double, curly, dotted, dashed and
in its own color), blinking, inverse, hidden, struck through and overlined. If you don't want
text to blink, `(setf *blink-seconds* nil)`.

## Themes

Seance comes with xterm's colors: `:xterm` is black on white, like xterm if you don't
configure it, and `:xterm-dark` is light gray on black. For others, define your own in
`init.lisp`, or load a plugin that has some:

```lisp
(define-theme :mine
  :background "#101418" :foreground "#d8dee4" :cursor "#ffb052"
  :black "#1c2228" :red "#e06c75" :green "#98c379" :yellow "#e5c07b"
  :blue "#61afef" :magenta "#c678dd" :cyan "#56b6c2" :white "#abb2bf"
  :bright-black "#5c6370" :bright-red "#ff8a93")
(use-theme :mine)
```

`use-theme` goes after the theme or its plugin. `next-theme`, from Option-X, goes through all
the themes there are.

A color is `"#rrggbb"` or `(r g b)`. All of them are optional:

| Color | For | If you leave it out |
|---|---|---|
| `:background`, `:foreground` | The window, and text without a color | Xterm's |
| `:cursor`, `:cursor-text` | The cursor, and the character under it | The foreground, the background |
| `:bold` | Bold text without a color | Like other text |
| `:selection`, `:selection-text` | Behind selected text, and the text | A mix, the text's own colors |
| `:black` to `:white`, `:bright-black` to `:bright-white` | The 16 ANSI colors, in the order black, red, green, yellow, blue, magenta, cyan, white | Xterm's |
| `:palette` | Any of the 256 colors by number: `(208 "#ff8800" 236 "#1c2228")` | Xterm's |
| `:bar-background`, `:bar-foreground` | The bottom bar and the tab bar | A mix of background and foreground |
| `:divider` | The lines between panes | The same |

To change one color of a theme, put it in front of the others:

```lisp
(apply 'define-theme :my-other :red "#ff5544" (theme-colors :mine))
```

Evaluating `define-theme` for the current theme shows it at once, so you can try colors
from Emacs. The variables a theme sets, such as `*cursor-color*` and `*palette*`, can
be changed on their own too.

Programs can change colors as well, with the usual escape codes (OSC 4, 10, 11 and 12).
That affects only their own buffer, and lasts until they reset it, also when you change
the theme. If one leaves its colors behind, this brings back the theme's:

```sh
printf '\e]104\a\e]110\a\e]111\a\e]112\a'
```

## Plugins

A plugin is Lisp that you load by name from `init.lisp`:

```lisp
(use-plugin :which-key)
(setf *which-key-delay* 0.2)            ; its settings go after it
```

That loads `~/.config/seance/plugins/which-key.lisp`. A plugin with several files is a
folder instead, with an ASDF system that lists them. The folder, the `.asd` file and the
system all have the plugin's name:

```lisp
;;;; ~/.config/seance/plugins/notes/notes.asd
(defsystem "notes"
  :serial t
  :components ((:file "store")          ; store.lisp, next to this file
               (:file "commands")))
```

After editing a plugin, run `reload-plugin` from Option-X, or press Cmd-R to load
`init.lisp` and all its plugins again. Both compile from source, in the app too. If a
plugin fails, the bottom bar says so and the rest of `init.lisp` still loads. To remove
one, delete its line and restart.

To write one:

- Start each Lisp file with `(in-package :seance)`, and names with the plugin's name.
- Use `defvar` for settings, so loading it again keeps what you set.
- If a value should be different in each window, use `define-window-variable` instead of
  `defvar`. `*frame-hook*` runs once for each window, so what it remembers from one frame to
  the next usually is.
- Add functions to hooks by name, `'my-function`, so loading it again doesn't add them twice.
- A library in `:depends-on` has to be installed already. Seance doesn't download any.
- Keep the files next to the `.asd` file. `find-function` takes `src/draw.lisp` for Seance's own.

A plugin can do anything `init.lisp` can, so read one before you load it.

## Drawing, and calling SDL yourself

`*frame-hook*` runs whenever a window is drawn, after the panes and the bottom bar, and what it draws
lands on top. Sizes and places are in points, from the window's top left corner:

```lisp
(defun draw-badge ()
  (draw-rectangle (- (window-width) 14) 6 8 8 *cursor-color* 200))
(add-hook *frame-hook* 'draw-badge)
```

Seance only draws when something happens: a key, the mouse, output from a shell, or Lisp that
Emacs evaluates. Otherwise it draws once a second, which is enough for a
clock in the bottom bar. Something that moves asks for its next frame with `(redraw)`, and
something that changes in half a second with `(redraw 0.5)`, each time it's drawn:

```lisp
(defun draw-pulse ()
  (draw-rectangle (- (window-width) 14) 6 8 8 *cursor-color*
                  (round (* 127 (1+ (sin (* 4 (now)))))))
  (redraw))
(add-hook *frame-hook* 'draw-pulse)
```

That keeps the computer busy, so stop asking when it's done. `*frames-per-second*` is the
most it draws, and `*idle-frames-per-second*` is that once a second.

`draw-text`, `make-texture`, `add-quad`, `clipboard-text`, `set-window-title` and
`resize-window` work the same way, and none of them need SDL. When you want something they
don't do, call SDL3 directly. It's in a package of its own, `sdl`:

```lisp
(sdl:define-functions
  ("SDL_SetRenderDrawColor" sdl::set-render-draw-color sdl:bool (renderer :pointer)
   (red :uint8) (green :uint8) (blue :uint8) (alpha :uint8))
  ("SDL_RenderLine" sdl::render-line sdl:bool (renderer :pointer)
   (x1 :float) (y1 :float) (x2 :float) (y2 :float)))

(defun draw-diagonal ()
  (draw-now)                            ; send what's waiting, so this lands on top
  (let ((renderer (window-renderer *window*)))
    (sdl:set-render-draw-color renderer 255 80 80 255)
    (sdl:render-line renderer 0.0 0.0
                     (float (window-width) 1.0) (float (window-height) 1.0))))
(add-hook *frame-hook* 'draw-diagonal)
```

`(window-handle *window*)` is SDL's window. Functions on `*event-hook*` get SDL's pointer
to every event before Seance looks at it, which `sdl:event-type` and the others in
`sdl.lisp` read. Draw only from `*frame-hook*`, not from Sly.

## Where things are

`src/` loads in this order (the list is in `seance.asd`), and each file only builds
on the ones above it.

| File in `src/` | What's in it |
|---|---|
| `package.lisp` | The one package, `seance`, and `sdl` for the C functions of SDL3 |
| `paths.lisp` | Where files are, from source or in the app |
| `sdl.lisp` | The C functions of SDL3 and SDL3_ttf, as `sdl:...`, and what's in SDL's events |
| `pty.lisp` | Starting a shell, reading from it and writing to it, and waiting for output from any of them |
| `core.lisp` | What everything's built with: `defcommand`, keymaps, hooks, `advise`, `message`, errors, the lock, `redraw` |
| `window.lisp` | Windows, `select-window` and what each has of its own, the clipboard, waiting for events, and drawing rectangles and pictures. The rest of Seance uses this, not SDL. |
| `theme.lisp` | Colors and themes: `define-theme`, `use-theme` |
| `terminal.lisp` | A shell and its screen, through libghostty-vt: text, cursor, selection, scrolling |
| `font-families.lisp` | The installed fonts, and finding one by the name of its family, on macOS and Linux |
| `fonts.lisp` | Font settings, and turning characters into pictures |
| `panes.lisp` | Dividing the window: panes, splits and tabs, their sizes, and the pane commands |
| `draw.lisp` | Drawing the window: `draw-frame`, `draw-text`, `draw-cursor` |
| `bar.lisp` | The bottom bar. `mode-line` is its text. |
| `minibuffer.lisp` | The prompt in the bottom bar: `ask`, completion, history |
| `buffers.lisp` | Naming, switching and ending buffers |
| `tabs.lisp` | The tab commands, and the bar at the top |
| `keys.lisp` | From a key press to a command, or to bytes for the shell |
| `mouse.lisp` | Clicking panes and tabs, dragging the lines between panes, selecting, the wheel, and mouse reporting to programs |
| `commands.lisp` | Everyday commands: copy, paste, text size, `search-fonts`, scroll, clear, Option-X |
| `events.lisp` | What SDL says happened, passed on to `keys.lisp` and `mouse.lisp` |
| `windows.lisp` | Opening, closing and going between windows, and the settings for that |
| `develop.lisp` | Commands for changing Seance: Option-:, find source, load init, restore, plugins, the Sly server |
| `update.lisp` | `update-seance` and `restart-seance`: getting a newer build of the app |
| `help.lisp` | Option-H: looking up what's defined, `show-help`, which puts it on screen, and `find-undocumented` |
| `bindings.lisp` | The default keys, all in one place |
| `mac.lisp` | What only macOS has: asking about programs, calling Objective-C, sharing keys with the menu bar, the Dock icon, and unpacking and checking an update |
| `linux.lisp` | What only Linux has: the same about programs, and opening a window when you start it again |
| `main.lisp` | `start`, and the frame loop: input, the shells, and drawing every window |
| `app.lisp` | Starting as an app, on either |

| Elsewhere | |
|---|---|
| `init.lisp` | The configuration new users start with |
| `seance`, `run.lisp`, `load.lisp` | Starting from source |
| `scripts/build.sh`, `scripts/mac-parts.sh`, `scripts/build-linux.sh`, `scripts/publish.sh`, `scripts/test.sh` | Building the app on a Mac, getting its SBCL and SDL3, building on Linux, publishing it from your own Mac, running the tests |
| `.github/workflows/app.yml`, `scripts/set-up-github-mac.sh` | Building and publishing the app at GitHub |
| `.github/workflows/retry.yml` | Trying again when GitHub had no Mac free |
| `tests/tests.lisp` | Checks that don't need a window |
| `assets/icon.svg`, `assets/icon-small.svg` | The app's icon, and a bolder drawing of it for 32 pixels and below |
| `vendor/cl-libghostty` | The binding, unmodified, pinned at commit 39c4b33. It builds libghostty-vt 1.0.2. |

A new command goes in `commands.lisp` with its key in `bindings.lisp`. A new subject
gets its own file, added to `seance.asd` above `bindings`. If only you want it, it
goes in `~/.config/seance/init.lisp` instead.

Everything about one shell and its screen is in a `terminal` object. `*terminal*` is
the current one, like Emacs' current buffer, and `*terminals*` is all of them. The
current pane always shows `*terminal*`.

It's the same with windows: `*window*` is the current one, and `*tabs*`, `*pane*`,
`*terminal*`, `*help*` and other window variables hold what's in it. They're ordinary
variables, and `select-window` swaps all of them at once. So most code doesn't have to know
that there are several windows.

## Not there yet

Color emoji, ligatures, the bell, images, and searching the
scrollback.
