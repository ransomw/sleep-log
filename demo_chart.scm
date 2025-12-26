;; Required for generic functions to merge correctly
(use-modules (oop goops))
(default-duplicate-binding-handler)


(use-modules (charting))

;; Define your data: a list of (x . y) pairs
(define my-data
  '((0 . 5) (1 . 10) (2 . 15) (3 . 12) (4 . 20)))

;; In the actual guile-charting implementation,
;; you define a chart object and add a series to it.
(let ((c (make <chart>
           #:title "Corrected Line Graph"
           #:x-axis (make <linear-axis> #:label "Time")
           #:y-axis (make <linear-axis> #:label "Value"))))

  ;; Add the data series
  (chart-add-series! c "Series 1" my-data)

  ;; Render to SVG
  (chart-write c "output.svg"))
