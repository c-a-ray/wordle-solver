(ql:quickload :wordle-solver)

(let* ((port-str (uiop:getenv "PORT"))
       (port (if port-str (parse-integer port-str) 8080)))
  (format t "Starting server on port ~A~%" port)
  (handler-case
      (solver-server:start-server port)
    (error (e)
      (format t "Error starting server: ~A~%" e)
      (sb-ext:quit :unix-status 1)))
  
  (loop
    (sleep 3600)))
