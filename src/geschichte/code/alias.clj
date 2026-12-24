(ns geschichte.code.alias
  "Names that stand for others, for `geschichte.code`.

  A reader sees one file. That \"app.Task\" is the class \"app.model.Task\", or
  that `job.task` holds one, is said in others. So a form has `:aliases`, pairs of
  a name and what it stands for, and they are followed when all files are known:

    [\"app.Task\" \"app.model.Task\"]    the same thing by another name
    [\"app.Job.task*\" \"app.Task*\"]    what is in the first is what is in the
                                     second, unless it is defined itself: the
                                     members of what an attribute holds, of the
                                     class that another extends, or of a module
                                     that another takes everything from

  What is in a thing has its name and more, after one of the characters .([#"
  (:require [clojure.string :as str]))

(defn- boundary? [^String name i]
  (or (= i (.length name)) (<= 0 (.indexOf ".([#" (int (.charAt name i))))))

(defn- next-boundary [^String name i]
  (loop [i (inc (long i))] (if (or (>= i (.length name)) (boundary? name i)) (min i (.length name)) (recur (inc i)))))

(defn- outside
  "The `targets` of `part*` without those in the part itself, like \"app.Kind*\"
  for \"app*\", when the name goes on with one of these: \"app.Kind.A\" is not
  \"app.Kind.Kind.A\", and so on forever."
  [part more targets]
  (let [inside #(when (and (str/starts-with? % part) (< (inc (count part)) (count %)) (boundary? % (count part)))
                  (subs % (count part) (dec (count %))))]
    (cond->> targets
      (some #(when-let [own (inside %)] (and (str/starts-with? more own) (boundary? more (count own)))) targets)
      (remove inside))))

(defn- step
  "The names that `name` stands for by its longest part that is an alias."
  [aliases defined? ^String name]
  (loop [i (.length name)]
    (when (pos? i)
      (or (when (boundary? name i)
            (let [part (subs name 0 i) more (subs name i)]
              (or (seq (map #(str % more) (aliases part)))
                  (when-let [targets (and (seq more) (seq (outside part more (aliases (str part "*")))))]
                    ;; A part of its own hides that of the other.
                    (when-not (let [end (next-boundary name i)]
                                (and (< end (.length name)) (defined? (subs name 0 end))))
                      (map #(str (subs % 0 (dec (count %))) more) targets))))))
          (recur (dec i))))))

(defn resolve-name
  "The set of names that `name` finally stands for, itself if it is `defined?` or
  no alias. More than one when it has several meanings, such as a method of one of
  several classes. `aliases` is a function of an alias to a collection."
  [aliases defined? name]
  (loop [[name & left] [name] seen #{} found #{}]
    (cond
      (nil? name) found
      (seen name) (recur left seen found)
      ;; Aliases may go in circles that make a name longer.
      (or (< 100 (count seen)) (< 1000 (count name))) (recur left seen (conj found name))
      :else
      (let [targets (when-not (defined? name) (step aliases defined? name))]
        (if targets
          (recur (into (vec targets) left) (conj seen name) found)
          (recur left (conj seen name) (conj found name)))))))

(defn last-part
  "What a name ends with, after its last boundary."
  [^String name]
  (loop [i (dec (.length name))]
    (if (or (neg? i) (boundary? name i)) (subs name (inc i)) (recur (dec i)))))

(defn ->text [[name target]] (str name " -> " target))
(defn ->pair [text] (str/split text #" -> " 2))
