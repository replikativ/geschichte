(ns geschichte.code.pdf
  "The text of PDF files for `geschichte.code`, read by lesart, see `lesart.pdf` for
  the forms and their names.

  Optional. Requires `org.replikativ/lesart` and `org.apache.pdfbox/pdfbox` (the
  `:lesart` and `:pdf` aliases)."
  (:require [lesart.pdf :as pdf]))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure pdf/reader]})`, and
  for `geschichte.code/diff`."
  (pdf/reader))
