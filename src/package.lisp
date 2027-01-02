(defpackage :cl-physics
  (:use :cl)
  (:export

   #:main

   ;; threading macros
   #:->>
   #:<<-
   #:io

   ;; tables
   #:read-csv              ; (string -> list of rows)
   #:transpose             ; (list -> list)
   #:generate-table        ; (string -> table), cells are (value . 0)
   #:append-headers        ; (headers, table -> table)
   #:find-col              ; (string, table -> column)
   #:remove-col            ; (string, table -> table)
   #:insert-col            ; (header, cells, table -> table)
   #:merge-uncertainty     ; (value-col-name, error-col-name, table -> table)
   #:combine-cols          ; (out, in, fn, fn-err, fn-unit, table -> table)
                           ; fn      : (v1 v2 ...)          -> value
                           ; fn-err  : (z v1 e1 v2 e2 ...)  -> uncertainty
                           ; fn-unit : (u1 u2 ...)          -> unit
   #:col-name              ; (column -> string)
   #:col-unit              ; (column -> unit)
   #:col-values            ; (column -> cells)
   #:col-size              ; (column -> int)

   ;; cells
   #:value                 ; (cells -> numbers)
   #:uncertainty           ; (cells -> numbers)
   #:uncertainty-filler-c  ; (numbers -> cells), pairs each with 0
   #:uncertainty-filler-t  ; (list of number lists -> list of cell lists)

   ;; lists
   #:zip                   ; (list, list -> list of pairs)

   ;; generators
   #:g-linear              ; (start, step, count -> numbers)
   #:g-const               ; (number, count -> numbers)
   #:g-fun                 ; (start, count, fn -> numbers)

   ;; units
   #:parse-unit            ; (string -> unit)
   #:normalize-unit        ; (unit -> unit)
   #:^-u                   ; (unit, power -> unit)
   #:*-u                   ; (unit, unit -> unit)
   #:/-u                   ; (unit, unit -> unit)
   
   ;; display
   #:render-table-text     ; (table -> string)
   #:render-table-latex    ; (table -> string)
   #:peek                  ; (table) shows table as string
   #:peek-latex            ; (table) shows table as string
   #:ask                   ; (name, function, col, table) shows result
   #:ask-e                 ; (name, function, col, table) shows result

   #:plot                  ; (graph, table -> string)

   ;; maths
   #:sum                   ; (list -> int)
   #:mean                  ; (list -> int)
   #:variance              ; (list -> int)
   #:stdev                 ; (list -> int)
   ))

(defpackage :cl-physics-user
  (:use :cl :cl-physics))
