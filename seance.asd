(defsystem "seance"
  :version "0.1.0"
  :description "Seance, a terminal emulator you extend from the inside, on libghostty-vt."
  :depends-on ("cffi" "cl-libghostty" "sb-posix" "sb-introspect" "sb-bsd-sockets")
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "paths")        ; where things are, from source or in the app
               (:file "raylib")       ; window, GPU and input: calls into C
               (:file "pty")          ; the shell on the other end
               (:file "core")         ; commands, keymaps, hooks, advice, messages, errors
               (:file "theme")        ; colors and themes
               (:file "terminal")     ; a shell and its screen, through libghostty-vt
               (:file "fonts")        ; characters to pictures
               (:file "panes")        ; dividing the window: panes, splits and tabs
               (:file "draw")         ; the window
               (:file "bar")          ; the bottom bar
               (:file "minibuffer")   ; the prompt in the bottom bar
               (:file "buffers")      ; naming, switching and ending buffers
               (:file "tabs")         ; tab commands and the bar at the top
               (:file "keys")         ; the keyboard
               (:file "mouse")        ; the mouse
               (:file "commands")     ; everyday commands, and Cmd-X
               (:file "develop")      ; changing Seance while it runs
               (:file "help")         ; reading about all of it, after Cmd-H
               (:file "bindings")     ; the default keys
               (:file "main")         ; startup and the frame loop
               (:file "app")))        ; starting inside Seance.app
