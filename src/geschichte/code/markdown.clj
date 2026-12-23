(ns geschichte.code.markdown
  "Reads Markdown files for `geschichte.code`, with the links and properties of
  Obsidian.

  Optional. Requires the libraries of the `:markdown` alias, see
  `geschichte.markdown`.

  Names start with the path of the file. Its forms are

    :section   \"notes/plan.md#Costs\", a heading with the text up to the next one
    :document  \"notes/plan.md\", the text before the first heading
    :property  \"notes/plan.md#property-status\", of the YAML at the top

  A section also defines \"notes/plan.md#^id\" for each block with an Obsidian
  anchor in it, and its heading as links spell it, \"notes/plan.md#open-questions\".
  A file defines what wiki links may call it, in lower case: \"[[plan]]\",
  \"[[notes/plan]]\", and its aliases.

  Forms use what they link to: \"notes/budget.xlsx\" or \"notes/other.md#costs\" for
  links with a path, \"[[plan]]\" or \"[[plan#costs]]\" for wiki links. Which file a
  wiki link means is not decided here: two files may define \"[[plan]]\". They also
  use the vars, and have the keywords, that are named with their namespace in
  inline code, like `geschichte.repo/commit!`."
  (:require [clj-yaml.core :as yaml]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [geschichte.markdown :as markdown])
  (:import [java.net URLDecoder]
           [java.nio.charset CharacterCodingException]
           [java.nio.file InvalidPathException Path]))

(def ^:private max-nodes 200000)

(defn- slug
  "A heading as GitHub names it in links."
  [heading]
  (-> (str/lower-case heading) (str/replace #"[^\p{L}\p{M}\p{N}\p{Pc}\- ]" "") (str/replace " " "-")))

(defn- anchor
  "What a link has after the #. Of nested headings, \"A#B\", it is the last."
  [fragment]
  (when-not (str/blank? fragment)
    (if (str/starts-with? fragment "^") fragment (slug (str/trim (peek (str/split fragment #"#")))))))

(defn- with-anchor [name fragment]
  (if-let [anchor (anchor fragment)] (str name "#" anchor) name))

(defn- note [name] (str/lower-case (str/replace (str/trim name) #"(?i)\.(md|markdown)$" "")))
(defn- wiki [name] (str "[[" name "]]"))

(defn- notes
  "What wiki links may call a file: \"a/b/c\", \"b/c\" and \"c\"."
  [path]
  (map #(str/join "/" %) (take-while seq (iterate rest (str/split (note path) #"/")))))

(defn- wiki-uses [path {:keys [target fragment]}]
  (if (str/blank? target)
    (when (anchor fragment) [(with-anchor path fragment)])
    (let [target (str/replace (note target) #"^/+" "")]
      (cond-> [(wiki target)]
        (anchor fragment) (conj (wiki (with-anchor (peek (str/split target #"/")) fragment)))))))

(defn- link-use
  "The path a link leads to, nil if that is not in the repository."
  [path target]
  (when-not (re-find #"^(?:[a-zA-Z][a-zA-Z0-9+.-]*:|//)|^$" target)
    (try
      (let [decode #(URLDecoder/decode (str/replace % "+" "%2B") "UTF-8")
            [file fragment] (str/split target #"#" 2)
            file (decode (str/replace file #"\?.*" ""))
            root (Path/of "/" (make-array String 0))
            from (.resolve root ^String path)
            to (if (= "" file) from (.normalize (.resolveSibling from ^String file)))]
        (when-not (= root to)
          (with-anchor (subs (str to) 1) (some-> fragment decode))))
      (catch IllegalArgumentException _ nil)
      (catch InvalidPathException _ nil))))

(defn- descendants-of [nodes] (mapcat #(tree-seq (comp seq :children) :children %) nodes))

(defn- plain
  "The text of a heading without its formatting."
  [node]
  (let [text (fn plain-text [{:keys [text literal math reference children]}]
               (or text literal (:raw math) (:label reference) (:target reference)
                   (str/join (map plain-text children))))]
    (str/replace (str/trim (text node)) #"\s+" " ")))

(defn- block-anchors [source nodes]
  (for [{:keys [kind from to]} nodes :when (= :Paragraph kind)
        :let [[_ id] (re-find #"(?:\A|\s)(\^[A-Za-z0-9-]+)\s*\z" (subs source from to))] :when id]
    id))

(defn- content
  "What the syntax `nodes` use and define."
  [path source nodes]
  (let [found (descendants-of nodes)
        code (keep #(when (= :Code (:kind %)) (:literal %)) found)
        base (last (notes path))]
    {:defines (into #{} (mapcat #(vector (str path "#" %) (wiki (str base "#" %)))) (block-anchors source found))
     :uses (into (into #{} (mapcat #(if (= :link (:kind %)) (some-> (link-use path (:target %)) vector) (wiki-uses path %)))
                       (markdown/link-references {:nodes nodes}))
                 (filter #(re-matches #"[a-zA-Z][\w.*+!?<>=-]*/[a-zA-Z*+!?<>=_-][\w.*+!?<>='-]*" %)) code)
     :keywords (into #{} (comp (filter #(re-matches #":[a-zA-Z][\w.-]*/[a-zA-Z][\w.*+!?<>='-]*" %)) (map edn/read-string)) code)}))

(defn- form [path kind name text {:keys [defines uses keywords]}]
  {:ns path :kind kind :name name :text text :defines (set defines) :uses (set uses) :keywords (set keywords)})

(defn- properties [path properties]
  (for [[key value] properties
        :let [name (str key)
              ;; A link in a property is a string there.
              links (when (seq (filter string? (tree-seq coll? seq value)))
                      (->> (filter string? (tree-seq coll? seq value))
                           (mapcat #(re-seq #"\[\[([^\[\]|#]*)(?:#([^\[\]|]*))?(?:\|[^\[\]]*)?\]\]" %))
                           (mapcat (fn [[_ target fragment]] (wiki-uses path {:target target :fragment fragment})))))]]
    (form path :property name
          (str/trim (yaml/generate-string {name value} :dumper-options {:flow-style :block}))
          {:defines [(str path "#property-" name)] :uses links})))

(defn- sections [path source from nodes]
  (let [starts (cons nil (filter :heading-level nodes))
        pieces (loop [nodes nodes pieces [[]]]
                 (if-let [node (first nodes)]
                   (recur (rest nodes) (if (:heading-level node) (conj pieces [node]) (conj (pop pieces) (conj (peek pieces) node))))
                   pieces))
        base (last (notes path))]
    (second
     (reduce
      (fn [[seen forms] [heading nodes next-heading]]
        (let [text (str/trimr (subs source (if heading (:from heading) from) (if next-heading (:from next-heading) (count source))))
              {:keys [defines] :as content} (content path source nodes)]
          (cond
            heading
            (let [name (plain heading)
                  slug (slug name)
                  n (get seen slug 0)
                  ;; Links count headings of the same name.
                  link (if (pos? n) (str slug "-" n) slug)]
              [(assoc seen slug (inc n))
               (conj forms (form path :section name text
                                 (assoc content :defines (into defines [(str path "#" name) (str path "#" link)
                                                                        (wiki (str base "#" link))]))))])
            :else [seen (conj forms (form path :document nil (str/triml text) content))])))
      [{} []]
      (map vector starts pieces (concat (rest starts) [nil]))))))

(defn- read-markdown [path payload]
  (let [source (try (markdown/decode payload)
                    (catch CharacterCodingException _ (throw (ex-info "Not UTF-8" {:type ::unreadable}))))
        {:keys [nodes body-from frontmatter diagnostics]} (markdown/parse source {:max-nodes max-nodes})
        found (:properties frontmatter)
        aliases (get found "aliases" (get found "alias"))
        aliases (filter #(and (string? %) (not (str/blank? %))) (if (sequential? aliases) aliases [aliases]))
        [document & sections] (sections path source body-from nodes)]
    (cond->
     {:ns path
      ;; Always there, for what links to the file.
      :forms (-> [(update document :defines into (cons path (map wiki (concat (notes path) (map note aliases)))))]
                 (into (if (and frontmatter (nil? found) (pos? (long (:to frontmatter))))
                         ;; Not valid, but it may still change.
                         [(form path :property nil (str/trim (:raw frontmatter)) {:defines [(str path "#properties")]})]
                         (properties path found)))
                 (into sections))}
      (seq diagnostics)
      (assoc :error (str "Properties are " (case (:kind (first diagnostics))
                                             :frontmatter/unclosed "not closed with ---"
                                             :frontmatter/not-a-map "no map"
                                             "no valid YAML"))))))

(def reader
  "For the index: `(code/index! conn {:readers [code/clojure markdown/reader]})`,
  and for `geschichte.code/diff`."
  {:name :markdown :version 1 :extensions #{"md" "markdown"} :max-bytes markdown/max-source-bytes
   :read read-markdown})
