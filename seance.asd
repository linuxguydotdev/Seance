(defsystem "seance"
  :version "0.3.2"
  :description "Seance, a terminal emulator you extend from the inside, on libghostty-vt."
  :depends-on ("cffi" "cl-libghostty" "sb-posix" "sb-introspect" "sb-bsd-sockets")
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "paths")        ; where things are, from source or in the app
               (:file "sdl")          ; the C functions of SDL3, in a package of their own
               (:file "pty")          ; the shell on the other end
               (:file "core")         ; commands, keymaps, hooks, advice, messages, errors
               (:file "window")       ; the window, events, clipboard and drawing, through SDL3
               (:file "theme")        ; colors and themes
               (:file "terminal")     ; a shell and its screen, through libghostty-vt
               (:file "font-families") ; finding fonts by name
               (:file "fonts")        ; characters to pictures
               (:file "panes")        ; dividing the window: panes, splits and tabs
               (:file "draw")         ; the window
               (:file "bar")          ; the bottom bar
               (:file "minibuffer")   ; the prompt in the bottom bar
               (:file "buffers")      ; naming, switching and ending buffers
               (:file "tabs")         ; tab commands and the bar at the top
               (:file "keys")         ; the keyboard
               (:file "mouse")        ; the mouse
               (:file "commands")     ; everyday commands, and M-x
               (:file "events")       ; keys and the mouse, from SDL to keys and mouse
               (:file "windows")      ; opening, closing and going between windows
               (:file "develop")      ; changing Seance while it runs
               (:file "update")       ; getting a newer build of the app
               (:file "help")         ; reading about all of it, after Option-H
               (:file "bindings")     ; the default keys
               (:file "mac" :if-feature :darwin) ; what only macOS has
               (:file "linux" :if-feature :linux) ; and what only Linux has
               (:file "main")         ; startup and the frame loop
               (:file "app")))        ; starting as an app
