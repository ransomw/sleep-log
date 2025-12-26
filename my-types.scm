(define-module (my-types)
  #:use-module (oop goops)
  #:use-module (g-golf)
  #:export (<row-data> text-content))

(g-irepository-require "Gtk" #:version "4.0")
(gi-import "Gtk")

;; (define-class <row-data> (<gobject>) #:metaclass <gobject-class>)


(define-class <row-data> (<gobject>)
  (text-content #:accessor text-content
                #:init-keyword #:text-content
                #:init-value (list "a" "b" "c" "d")
  #:metaclass <gobject-class>))
