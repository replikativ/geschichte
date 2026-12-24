(ns geschichte.code.office
  "The files of Word, Excel, PowerPoint and LibreOffice for `geschichte.code`, read
  by lesart, see `lesart.office` for the forms and their names.

  Optional. Requires `org.replikativ/lesart` (the `:lesart` alias)."
  (:require [lesart.office :as office]))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure office/reader]})`.
  Of a workbook with more than 5,000 cells it reads formulas and text only, up
  to that number, and says so in the `:error` of the file."
  (office/reader))

(def complete-reader
  "For `geschichte.code/diff`: reads every cell, up to half a million."
  (office/reader {:every-cell? true}))
