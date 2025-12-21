(defpackage :solver-views
  (:use :cl :spinneret)
  (:import-from :wordle-guess #:word #:colors)
  (:export #:render-index #:render-game-state))

(in-package :solver-views)

;; Configure Spinneret to use HTML5
(defparameter *s-html5* t)

(defmacro with-page-layout ((&key title) &body body)
  `(with-html-string
     (:doctype)
     (:html
      (:head
       (:title (or ,title "Wordle Solver"))
       (:meta :charset "UTF-8")
       (:meta :name "viewport" :content "width=device-width, initial-scale=1.0")
       (:script :src "https://unpkg.com/htmx.org@1.9.10")
       (:link :rel "stylesheet" :href "/static/css/style.css"))
      (:body
       (:div :id "root"
             ,@body)
       (:script :src "/static/js/app.js")))))

(defun render-cell (letter color &key active row-idx col-idx)
  "Renders a single cell. If ACTIVE is true, renders input fields."
  (let ((classes (format nil "cell ~A" (string-downcase (symbol-name color)))))
    (with-html
      (:div :class classes
            (if active
                (progn
                  ;; Hidden input for color
                  (:input :type "hidden"
                          :name (format nil "color-~D" col-idx)
                          :value (string-downcase (symbol-name color)))
                  ;; Visible input for letter
                  (:input :class "cell-input"
                          :type "text"
                          :name (format nil "letter-~D" col-idx)
                          :maxlength "1"
                          :autocomplete "off"
                          :value letter
                          :data-row row-idx
                          :data-col col-idx))
                ;; Static display for history
                (:span (or letter "")))))))

(defun render-grid (history current-guess-num &key current-letters current-colors)
  "Renders a 6x5 grid based on guess history and current guess number."
  ;; History is a plist: (:1 #<GUESS> :2 #<GUESS>)
  ;; We extract the objects into a simple list for easier indexing
  (let ((history-items (loop for (key val) on history by #'cddr collect val)))
    (with-html
      (:div :class "grid-container"
            (:div :class "grid"
                  (dotimes (r 6)
                    (let* ((guess-num (1+ r))
                           (is-current (= guess-num current-guess-num))
                           (guess-obj (nth r history-items)))
                      (if is-current
                          ;; Active row (input form)
                          (:form :hx-post "/guess"
                                 :hx-target "#app-container"
                                 :hx-swap "outerHTML"
                                 :class "grid-row active-row"
                                 (dotimes (c 5)
                                   (let ((l (if current-letters (nth c current-letters) ""))
                                         (col (if current-colors (nth c current-colors) :empty)))
                                     (render-cell l col :active t :row-idx r :col-idx c)))
                                 ;; Hidden submit to catch Enter key
                                 (:button :type "submit" :class "hidden-submit" :style "display:none;"))

                          ;; History or empty row
                          (:div :class "grid-row"
                                (dotimes (c 5)
                                  (let ((letter (if guess-obj (string (char (word guess-obj) c)) ""))
                                        (color (if guess-obj (nth c (colors guess-obj)) :empty)))
                                    (render-cell letter color :active nil))))))))))))

(defun render-sidebar (suggestions)
  "Renders sidebar with suggestions for next guess."
  (with-html
    (:div :class "sidebar"
          (:div :class "sidebar-header" "Suggestions")
          (:div :class "suggestions-container"
                (if (and suggestions (listp suggestions))
                    (dolist (word suggestions)
                      (:div :class "suggestion-item"
                            :data-word word
                            (string-upcase word)))
                    (:div :class "no-matches"
                          (:p "No matches found")))))))

(defun render-game-state (history suggestions current-guess-num msg &key current-letters current-colors)
  "Renders the inner content of the app (Grid + Sidebar + Message)"
  (with-html
    (:div :id "app-container" :class "app-container"
          (render-sidebar suggestions)
          (:div :class "main-content"
                (:h1 :class "app-title" "Wordle Solver")
                (render-grid history current-guess-num
                             :current-letters current-letters
                             :current-colors current-colors)
                (:div :class "controls-container"
                      (:button :hx-post "/reset"
                               :hx-target "#app-container"
                               :hx-swap "outerHTML"
                               :class "reset-button"
                               "Reset Game")
                      (when msg
                        (:div :class (if (search "Error" msg) "message error-message" "message success-message")
                              msg)))))))

(defun render-index (&key history suggestions (current-guess-num 1) message)
  (with-page-layout (:title "Wordle Solver")
    (render-game-state history suggestions current-guess-num message)))
