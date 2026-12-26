(ns geschichte.ignore
  "Portable Gitignore interpretation for Geschichte worktrees."
  (:refer-clojure :exclude [await])
  (:require [clojure.string :as str]
            [geschichte.bytes :as bytes]
            [geschichte.repo :as repo]
            [is.simm.partial-cps.async :refer [await]])
  #?(:cljs (:require-macros [geschichte.macros :refer [platform-async]]))
  #?(:clj (:require [geschichte.macros :refer [platform-async]])))

(defn- parent [path]
  (let [i (.lastIndexOf ^String path "/")]
    (if (neg? i) "" (subs path 0 i))))

(defn- unescaped-trailing-spaces [line]
  (loop [line line]
    (cond
      (not (str/ends-with? line " ")) line
      (str/ends-with? line "\\ ") (str (subs line 0 (- (count line) 2)) " ")
      :else (recur (subs line 0 (dec (count line)))))))

(defn- regex-quote [character]
  (if (contains? #{\* \? \. \+ \( \) \^ \$ \| \{ \} \[ \] \\} character)
    (str "\\" character)
    (str character)))

(defn- character-class
  "The regular expression of `[…]` at the beginning of `characters` and what is
  left of these, or nil if it does not end."
  [characters]
  (let [[negated? inner] (if (#{\! \^} (second characters)) [true (nnext characters)] [false (next characters)])
        ;; One that comes first is part of the class.
        [first-part others] (if (= \] (first inner)) [["\\]"] (next inner)] [[] inner])]
    (loop [characters others result first-part]
      (when-let [character (first characters)]
        (cond
          (= character \])
          ;; None matches a slash.
          [(str "(?!/)[" (when negated? "^") (apply str result) "]") (next characters)]

          (and (= character \[) (= \: (second characters)))
          (let [[name after] (split-with #(not= \: %) (nnext characters))
                named ({"alpha" "a-zA-Z" "digit" "0-9" "alnum" "a-zA-Z0-9" "upper" "A-Z" "lower" "a-z"
                        "space" "\\s" "xdigit" "0-9a-fA-F" "word" "\\w"} (apply str name))]
            (when (and named (= \] (second after)))
              (recur (nnext after) (conj result named))))

          (= character \\)
          (when-let [quoted (second characters)]
            (recur (nnext characters) (conj result (regex-quote quoted))))

          ;; Of a range that is the wrong way round, only the first counts.
          (and (= \- (second characters)) (not= \] (nth characters 2 \]))
               (pos? (compare character (nth characters 2))))
          (recur (drop 3 characters) (conj result (regex-quote character)))

          :else
          (recur (next characters)
                 (conj result (if (#{\[ \& \^ \~} character) (str "\\" character) (str character)))))))))

(defn- glob-regex [glob]
  (loop [characters (seq glob), result ""]
    (if-let [character (first characters)]
      (cond
        (= character \*)
        (if (= \* (second characters))
          (if (= \/ (nth characters 2 nil))
            (recur (drop 3 characters) (str result "(?:.*/)?"))
            (recur (drop 2 characters) (str result ".*")))
          (recur (next characters) (str result "[^/]*")))

        (= character \?)
        (recur (next characters) (str result "[^/]"))

        (= character \[)
        (if-let [[class others] (character-class characters)]
          (recur others (str result class))
          ;; Without an end, as in Git, it matches nothing.
          "(?!)")

        (= character \\)
        (if-let [quoted (second characters)]
          (recur (nnext characters) (str result (regex-quote quoted)))
          (recur (next characters) (str result "\\\\")))

        :else
        (recur (next characters) (str result (regex-quote character))))
      result)))

(defn- parse-line [base order raw-line]
  (let [line (-> raw-line (str/replace #"\r$" "") unescaped-trailing-spaces)]
    (when-not (or (str/blank? line)
                  (str/starts-with? line "#"))
      (let [negated? (str/starts-with? line "!")
            pattern (if negated? (subs line 1) line)
            directory? (str/ends-with? pattern "/")
            pattern (str/replace pattern #"/+$" "")
            anchored? (str/starts-with? pattern "/")
            pattern (str/replace pattern #"^/+" "")
            slash? (str/includes? pattern "/")
            whole? (or anchored? slash?)
            under (if (str/blank? base) "" (str base "/"))
            plain? (fn [pattern] (not (re-find #"[*?\[\\]" pattern)))]
        {:base base
         :order order
         :pattern raw-line
         :negated? negated?
         :directory? directory?
         :under under
         ;; Most patterns need no regular expression, and large repositories have
         ;; many: see `exclusion`.
         :literal (cond
                    (and whole? (plain? pattern)) [:path (str under pattern)]
                    (plain? pattern) [:name pattern]
                    (and (not whole?) (str/starts-with? pattern "*") (plain? (subs pattern 1))) [:ending (subs pattern 1)])
         ;; Of the path, or of the name at its end.
         :whole? whole?
         :regex (re-pattern (str "^" (when whole? (apply str (map regex-quote under))) (glob-regex pattern) "$"))}))))

(defn parse
  "The rules in the `text` of a `.gitignore` in the directory `base`, \"\" for the
  root."
  [base text]
  (into [] (keep-indexed #(parse-line base %1 %2)) (str/split text #"\n" -1)))

(defn rules
  "Load ordered rules from every worktree `.gitignore`. Returns directly on
   JVM and a partial-cps computation on ClojureScript."
  [conn]
  (platform-async
   (loop [paths (->> (repo/files conn)
                     (filter #(or (= % ".gitignore")
                                  (str/ends-with? % "/.gitignore")))
                     (sort-by (juxt #(count (str/split % #"/")) identity))
                     seq)
          result []]
     (if-let [path (first paths)]
       (let [content (bytes/decode-utf8 (await (repo/read conn path)))]
         (recur (next paths) (into result (parse (parent path) content))))
       result))))

(defn exclusion
  "A function of a path and whether it is that of a directory, which returns the
  last of the `rules` that matches the path itself, or nil. It excludes the path
  unless it is `:negated?`."
  [rules]
  (let [rules (vec rules)
        numbered (map-indexed (fn [i rule] (assoc rule :at i)) rules)
        by-kind (fn [kind]
                  (reduce (fn [found {[_ text] :literal :keys [at]}] (update found text (fnil conj ()) at))
                          {} (filter #(= kind (first (:literal %))) numbered)))
        ;; The last rule first.
        paths (by-kind :path)
        names (by-kind :name)
        endings (by-kind :ending)
        lengths (distinct (map count (keys endings)))
        others (mapv :at (rseq (into [] (remove :literal) numbered)))]
    (fn [path directory?]
      (let [name (subs path (inc (.lastIndexOf ^String path "/")))
            size (count name)
            applies? (fn [at]
                       (let [{:keys [under] :as rule} (rules at)]
                         (and (or directory? (not (:directory? rule)))
                              (or (= "" under) (str/starts-with? path under)))))
            literal (transduce (keep (fn [found] (first (filter applies? found)))) max -1
                               (list* (paths path) (names name)
                                      (for [length lengths :when (<= length size)] (endings (subs name (- size length))))))
            matches? (fn [at] (let [{:keys [regex whole?]} (rules at)] (re-matches regex (if whole? path name))))
            other (first (filter #(and (applies? %) (matches? %)) (take-while #(< literal %) others)))
            at (or other literal)]
        (when-not (neg? at) (rules at))))))

(defn ignoring
  "A function of the repository-relative path of a file, or, with a slash at its
  end, of a directory: the rule that excludes it, or nil. What is in an excluded
  directory is excluded: no rule brings it back, as in Git."
  [rules]
  (let [rule-of (exclusion rules)
        excluding (fn [path directory?]
                    (let [rule (rule-of path directory?)] (when-not (:negated? rule) rule)))]
    (fn [path]
      (let [directory? (str/ends-with? path "/")
            path (if directory? (subs path 0 (dec (count path))) path)]
        (loop [from 0]
          (if-let [slash (str/index-of path "/" from)]
            (or (excluding (subs path 0 slash) true) (recur (inc slash)))
            (excluding path directory?)))))))

(defn ignored?
  "Whether the `rules` exclude `path`. For many paths use `ignoring` once."
  [rules path]
  (some? ((ignoring rules) path)))

(defn filter-visible [rules paths]
  (remove (ignoring rules) paths))
