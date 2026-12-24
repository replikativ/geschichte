(ns geschichte.markdown
  "The syntax of Markdown, which is now in `lesart.markdown.syntax`. The names here
  stay for those that use them.

  Optional. Requires `org.replikativ/lesart` and the libraries of the `:markdown`
  alias."
  (:require [lesart.markdown.syntax :as syntax]))

(def max-source-bytes syntax/max-source-bytes)
(def max-syntax-nodes syntax/max-syntax-nodes)
(def max-syntax-depth syntax/max-syntax-depth)
(def syntax-profile syntax/syntax-profile)

(def ^{:arglists '([source])} source-bytes "See `lesart.markdown.syntax`." syntax/source-bytes)
(def ^{:arglists '([bytes])} decode "See `lesart.markdown.syntax`." syntax/decode)
(def ^{:arglists '([source])} revision "See `lesart.markdown.syntax`." syntax/revision)
(def ^{:arglists '([])} yaml-options "See `lesart.markdown.syntax`." syntax/yaml-options)
(def ^{:arglists '([source])} frontmatter "See `lesart.markdown.syntax`." syntax/frontmatter)
(def ^{:arglists '([document])} references "See `lesart.markdown.syntax`." syntax/references)
(def ^{:arglists '([document])} link-references "See `lesart.markdown.syntax`." syntax/link-references)
(def ^{:arglists '([source] [source {:keys [max-nodes]}])} parse "See `lesart.markdown.syntax`." syntax/parse)
(def ^{:arglists '([source expected-revision edits])} patch "See `lesart.markdown.syntax`." syntax/patch)
