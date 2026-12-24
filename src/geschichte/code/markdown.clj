(ns geschichte.code.markdown
  "Markdown files for `geschichte.code`, read by lesart, see `lesart.markdown` for
  the forms and their names.

  Optional. Requires `org.replikativ/lesart` and the libraries of the `:markdown`
  alias."
  (:require [lesart.markdown :as markdown]))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure markdown/reader]})`,
  and for `geschichte.code/diff`."
  (markdown/reader))
