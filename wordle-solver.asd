(asdf:defsystem :wordle-solver
  :name "Wordle Solver"
  :version "0.2"
  :author "Cody Ray"
  :license "MIT"
  :depends-on (:hunchentoot :cl-json :cl-csv :cl-ppcre :spinneret)
  :serial t
  :components ((:module "src"
                :components ((:file "utils")
                             (:file "wordle-guess")
                             (:file "solver" :depends-on ("wordle-guess"))
                             (:file "views" :depends-on ("wordle-guess"))
                             (:file "server" :depends-on ("wordle-guess" "solver" "utils" "views"))))))
