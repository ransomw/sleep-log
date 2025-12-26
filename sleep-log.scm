;; Required for generic functions to merge correctly
(use-modules (oop goops))
(default-duplicate-binding-handler)

(use-modules (g-golf))
(g-irepository-require "Gtk" #:version "4.0")
(gi-import "Gtk")

(use-modules (ice-9 match))
(use-modules (ice-9 rdelim))

(use-modules (my-types))

(gi-import-by-name "Gtk" "Application")
(gi-import-by-name "Gtk" "ApplicationWindow")
(gi-import-by-name "Gtk" "ColumnView")
(gi-import-by-name "Gtk" "ColumnViewColumn")
(gi-import-by-name "Gtk" "SignalListItemFactory")
(gi-import-by-name "Gtk" "Label")
(gi-import-by-name "Gtk" "ScrolledWindow")
(gi-import-by-name "Gio" "ListStore")

(define (for-each-with-index proc lst)
  (let loop ((index 0) (remaining lst))
    (if (not (null? remaining))
        (begin
          (proc index (car remaining))
          (loop (+ index 1) (cdr remaining))))))

;;;

(define (run-gtk-activate activate-cb)
  (let ((app (make <gtk-application> #:application-id "org.example.UniqAppId05")))
    (connect app 'activate activate-cb)
    (run app '())))

(define (empty-a-gtk-box box)
  (let loop ((child (get-first-child box)))
    (when child
      (remove box child)
      (loop (get-first-child box)))))

;;;

(define (merge-tm time-src date-src)
  ;; 1. Start with a copy of the date-src vector to keep
  ;; day, month, year, and timezone info intact.
  (let ((new-tm (vector-copy date-src)))
    ;; 2. Overwrite the time indices (0=sec, 1=min, 2=hour)
    ;; from the time-src vector into our new vector.
    (vector-set! new-tm 0 (vector-ref time-src 0))
    (vector-set! new-tm 1 (vector-ref time-src 1))
    (vector-set! new-tm 2 (vector-ref time-src 2))
    new-tm))

(define (store-entry entry)
  (display "storing sleep log entry")
  (let* ((start-tm (merge-tm (assoc-ref entry #:start-time)
                            (assoc-ref entry #:start-date)))
        (end-tm (merge-tm (assoc-ref entry #:end-time)
                          (assoc-ref entry #:end-date)))
        (log-entry (string-append
                    (strftime "%Y-%m-%d" start-tm)
                    ","
                    (strftime "%H:%M" start-tm)
                    ","
                    (strftime "%Y-%m-%d" end-tm)
                    ","
                    (strftime "%H:%M" end-tm)))
        (file-out (open-file "sleep-log.csv" "a")))
    (display log-entry)
    (display log-entry file-out)
    (newline file-out)
    (close-port file-out)))

(define (parse-time time-str)
  (with-exception-handler
      (lambda (ex) #:parse-exception)
    (lambda ()
      (car (strptime "%H:%M" time-str)))
    #:unwind? #t))

(define (parse-date date-str)
  (with-exception-handler
      (lambda (ex) #:parse-exception)
    (lambda ()
      (car (strptime "%Y-%m-%d" date-str)))
    #:unwind? #t))

;; (define (read-csv-file filename)
;;   (with-input-from-file filename
;;     (lambda ()
;;       (let loop ((line (read-line))
;;                  (acc '()))
;;         (if (eof-object? line)
;;             (reverse acc)
;;             (loop (read-line)
;;                   (cons (string-split line #\,) acc)))))))

(define (read-csv-file filename)
  (with-input-from-file filename
    (lambda ()
      ;; loop is a named let for recursion
      (let loop ((line (read-line))
                 (acc '()))
        (if (eof-object? line)
            (reverse acc) ;; Return the list of lists
            (loop (read-line)
                  ;; Split by comma and add to our accumulator
                  (cons (string-split line #\,) acc)))))))

(define (read-sleep-log-file filename)
  (define (row-to-start-and-end-tms start-end-row)
    (match start-end-row
      ((start-date-str start-time-str end-date-str end-time-str)
       (let* ((start-time (parse-time start-time-str))
              (start-date (parse-date start-date-str))
              (end-time (parse-time end-time-str))
              (end-date (parse-date end-date-str))
              (start-tm (merge-tm start-time start-date))
              (end-tm (merge-tm end-time end-date)))
         (cons start-tm end-tm)))
      (_ #:arg-error)))
  (map row-to-start-and-end-tms (read-csv-file filename))
  )

;;;

(define (build-sleep-log-box)
  (let ((log-box (make <gtk-box>
                   #:orientation 'vertical))
        (inputs-box (make <gtk-box>))
        (error-box (make <gtk-box>))
        (start-time-entry (make <gtk-entry>))
        (start-date-entry (make <gtk-entry>))
        (end-time-entry (make <gtk-entry>))
        (end-date-entry (make <gtk-entry>))
        (button (make <gtk-button>
                  #:label "Store")))

    (define (display-error msg)
      (empty-a-gtk-box error-box)
      (let ((label (make <gtk-label> #:label msg)))
        (append error-box label)
        ))

    (connect button
	           'clicked
	           (lambda (b)
               (let* ((start-time (parse-time (!text start-time-entry)))
                      (start-date (parse-date (!text start-date-entry)))
                      (end-time (parse-time (!text end-time-entry)))
                      (end-date (parse-date (!text end-date-entry))))

                 (display "planning to store entry")

                 (cond ((eq? start-time #:parse-exception)
                        (display "failed to parse start time")
                        (display-error "failed to parse start time"))
                       ((eq? start-date #:parse-exception)
                        (display "failed to parse start date")
                        (display-error "failed to parse start date"))
                       ((eq? end-time #:parse-exception)
                        (display "failed to parse end time")
                        (display-error "failed to parse end time"))
                       ((eq? end-date #:parse-exception)
                        (display "failed to parse end date")
                        (display-error "failed to parse end date"))
                       (else (begin
                               (display "no parse errors, calling store-entry")
                               (store-entry
                                (list (cons #:start-time start-time)
                                      (cons #:start-date start-date)
                                      (cons #:end-time end-time)
                                      (cons #:end-date end-date))))))

                 )))

    (append inputs-box start-time-entry)
    (append inputs-box start-date-entry)
    (append inputs-box end-time-entry)
    (append inputs-box end-date-entry)
    (append log-box inputs-box)
    (append log-box button)
    (append log-box error-box)

    log-box))


(define (setup-cb factory list-item)
  "Creates the widget for a cell (a Label)."
  (let ((label (make <gtk-label> #:xalign 0)))
    (set-child list-item label)))

(define (bind-cb factory list-item column-index)
  "Binds the data from the model to the cell widget."
  (let* ((row-obj (get-item list-item))
         (label (get-child list-item))
         (row-texts (text-content row-obj))
         (text (list-ref row-texts column-index)))
    (set-label label text)))

(define (build-sleep-table-box)
  (let* ((store (make <g-list-store>))
         (cv (make <gtk-column-view>
               #:model (make <gtk-no-selection> #:model store)))
         (scrolled (make <gtk-scrolled-window> #:child cv
                         #:vexpand #t
                         #:hexpand #t))
         (durations (read-sleep-log-file "sleep-log.csv"))
         )

    (for-each
     (lambda (duration)
       (let* ((start-tm (car duration))
              (end-tm (cdr duration))
              (start-time-str (strftime "%H:%M" start-tm))
              (start-date-str (strftime "%Y-%m-%d" start-tm))
              (end-time-str (strftime "%H:%M" end-tm))
              (end-date-str (strftime "%Y-%m-%d" end-tm)))
         (append store (make <row-data>
                         #:text-content
                         (list start-time-str start-date-str
                               end-time-str end-date-str)))))
     durations)

    ;; Define columns
    (for-each-with-index
     (lambda (col-idx col-name)
       (let ((factory (make <gtk-signal-list-item-factory>)))
         (connect factory 'setup setup-cb)
         ;; We use a closure to remember which column index we are binding
         (connect factory 'bind (lambda (f li) (bind-cb f li col-idx)))
         (let ((col (make <gtk-column-view-column>
                      #:title col-name
                      #:factory factory)))
           (append-column cv col))))
     (list "start time" "start date" "end time" "end date"))

    scrolled))


(define (activate-sleep-log-paned app)
  (let* ((window (make <gtk-application-window> #:application app))
         ;; Create the Paned widget (horizontal orientation)
         (paned  (make <gtk-paned> #:orientation 'horizontal))
         ;; Create two simple labels for the panels
         (nav-box (make <gtk-box> #:orientation 'vertical))
         (content-box (make <gtk-box>))
         (label2 (make <gtk-label> #:label "Right Side"))
         (new-entry-button (make <gtk-button>
                             #:label "New entry"))
         (list-button (make <gtk-button>
                        #:label "List"))
         (graph-button (make <gtk-button>
                         #:label "Graph")))


    (connect new-entry-button
	           'clicked
	           (lambda (b)
               (empty-a-gtk-box content-box)
               (let ((log-box (build-sleep-log-box)))
                 (append content-box log-box))
               ))

    (connect list-button
	           'clicked
	           (lambda (b)
               (empty-a-gtk-box content-box)
               (let ((sleep-table-box (build-sleep-table-box)))
                 (append content-box sleep-table-box))
               ))

    (connect graph-button
	           'clicked
	           (lambda (b)
               (empty-a-gtk-box content-box)
               (let ((placeholder-label
                      (make <gtk-label> #:label "Graph view!"))

                     ;; (graph-picture (make <gtk-picture>
                     ;;                  #:file (gio-file-new-for-path
                     ;;                          "line-chart.png")))

                     (graph-picture (gtk-picture-new-for-filename "line-chart.png"))

                     )
                 (append content-box placeholder-label)
                 (append content-box graph-picture)
                 )))

    (set-child window paned)

    ;; Set the start and end children
    ;; In GTK4, use set-start-child and set-end-child

    (set-start-child paned nav-box)
    (set-end-child paned content-box)

    (append nav-box new-entry-button)
    (append nav-box list-button)
    (append nav-box graph-button)

    (let ((log-box (build-sleep-log-box)))
      (append content-box log-box))


    (let* ((width
            ;; (get-width paned)
            400
            )
           (percentage 0.25) ;; for a 25% split
           (pos (inexact->exact (round (* width percentage)))))
      (set-position paned pos))

    (set-default-size window 400 300)
    (show window)))

(run-gtk-activate activate-sleep-log-paned)
