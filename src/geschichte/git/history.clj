(ns geschichte.git.history
  "What `git log` understands by its options that select commits: patterns, dates
  and paths."
  (:require [clojure.string :as str]
            [geschichte.repo :as repo])
  (:import [java.time DateTimeException Instant LocalDate LocalDateTime LocalTime
            OffsetDateTime ZoneOffset]
           [java.time.format DateTimeFormatter]
           [java.util Date]
           [java.util.regex Pattern PatternSyntaxException]))

(set! *warn-on-reflection* true)

(defn- basic->java
  "Git's patterns are POSIX basic ones: there `\\(`, `\\|` and the like are
  operators and `(`, `|` stand for themselves."
  [^String pattern]
  (loop [[character following & _ :as characters] (seq pattern) out [] in-set? false]
    (cond
      (nil? character) (apply str out)
      in-set? (recur (rest characters) (conj out character)
                     (not (and (= \] character) (not (#{\[ \^} (peek out))))))
      (= \\ character) (if (#{\( \) \{ \} \| \+ \?} following)
                         (recur (drop 2 characters) (conj out following) false)
                         (recur (drop 2 characters) (conj out character following) false))
      (#{\( \) \{ \} \| \+ \?} character)
      (recur (rest characters) (conj out \\ character) false)
      :else (recur (rest characters) (conj out character) (= \[ character)))))

(defn matcher
  "A predicate for texts with a line that matches `pattern`, which is read as
  `:basic` (Git's default), `:extended` or `:fixed`."
  [pattern {:keys [syntax ignore-case?] :or {syntax :basic}}]
  (let [source (case syntax
                 :basic (basic->java pattern)
                 :extended pattern
                 :fixed (Pattern/quote pattern))
        compiled (try
                   (Pattern/compile source (cond-> Pattern/MULTILINE
                                             ignore-case? (bit-or Pattern/CASE_INSENSITIVE
                                                                  Pattern/UNICODE_CASE)))
                   (catch PatternSyntaxException error
                     (throw (ex-info (str "invalid pattern '" pattern "': "
                                          (.getDescription error))
                                     {:exit 128 :pattern pattern}))))]
    (fn [text] (boolean (re-find compiled (str text))))))

(def ^:private seconds-per
  {"second" 1 "minute" 60 "hour" 3600 "day" 86400 "week" 604800})

(defn- ago ^Instant [^Instant now amount unit]
  (if-let [seconds (seconds-per unit)]
    (.minusSeconds now (* (long amount) (long seconds)))
    (let [time (.atOffset now ZoneOffset/UTC)]
      (.toInstant (if (= "month" unit)
                    (.minusMonths time amount)
                    (.minusYears time amount))))))

(defn parse-date
  "The time that `text` names for `--since` and its relatives, as a Date:
  `2024-05-01`, `2024-05-01 12:30`, with seconds and an offset as well, seconds
  since 1970, `2 weeks ago`, `2.weeks`, `yesterday`, `today` or `now`. Without an
  offset it is in UTC, which is how times are shown, and without a time it is the
  start of the day."
  ([text] (parse-date text (Instant/now)))
  ([text ^Instant now]
   (let [text (str/lower-case (str/trim text))
         start-of-day (fn [^LocalDate day] (.toInstant (.atStartOfDay day) ZoneOffset/UTC))
         today (.toLocalDate (.atOffset now ZoneOffset/UTC))
         [_ day time offset]
         (re-matches #"(\d{4}-\d{2}-\d{2})(?:[t ](\d{2}:\d{2}(?::\d{2}(?:\.\d+)?)?)\s*(z|[+-]\d{2}:?\d{2})?)?" text)
         [_ amount unit]
         (re-matches #"(\d+|an?|last)[\s.]+(second|minute|hour|day|week|month|year)s?(?:[\s.]+ago)?" text)]
     (Date/from
      (try
        (cond
          day (let [day (LocalDate/parse day)]
                (if time
                  (.toInstant (LocalDateTime/of day (LocalTime/parse time))
                              (ZoneOffset/of (case offset
                                               (nil "z") "Z"
                                               (str/replace offset #"^(...):?(..)$" "$1:$2"))))
                  (start-of-day day)))
          unit (ago now (or (parse-long amount) 1) unit)
          (= "now" text) now
          (= "today" text) (start-of-day today)
          (= "yesterday" text) (ago now 1 "day")
          (re-matches #"@?\d{5,}" text) (Instant/ofEpochSecond (parse-long (str/replace text "@" "")))
          :else (throw (DateTimeException. text)))
        (catch DateTimeException _
          (throw (ex-info (str "cannot read the date '" text "'") {:exit 128 :date text}))))))))

(defn age
  "How long ago `date` was, in Git's words."
  ([date] (age date (Instant/now)))
  ([^Date date ^Instant now]
   (let [seconds (- (.getEpochSecond now) (.getEpochSecond (.toInstant date)))
         say (fn [amount unit] (str amount " " unit (when (not= 1 amount) "s")))
         rounded (fn [amount per] (quot (+ (long amount) (quot (long per) 2)) (long per)))
         minutes (rounded seconds 60)
         hours (rounded minutes 60)
         days (rounded hours 24)]
     (if (neg? seconds)
       "in the future"
       (str (cond
              (< seconds 90) (say seconds "second")
              (< minutes 90) (say minutes "minute")
              (< hours 36) (say hours "hour")
              (< days 14) (say days "day")
              (< days 70) (say (rounded days 7) "week")
              (< days 365) (say (quot (+ days 15) 30) "month")
              (< days 1825) (let [months (quot (+ (* days 12 2) 365) (* 365 2))
                                  years (quot months 12)
                                  months (rem months 12)]
                              (if (pos? months)
                                (str (say years "year") ", " (say months "month"))
                                (say years "year")))
              :else (say (quot (+ days 183) 365) "year"))
            " ago")))))

(defn date-string
  "`date` as `git log --date=<mode>` writes it, in UTC."
  [^Date date mode]
  (if-not date
    ""
    (let [time (OffsetDateTime/ofInstant (.toInstant date) ZoneOffset/UTC)
          with (fn [pattern]
                 (.format time (DateTimeFormatter/ofPattern pattern java.util.Locale/ENGLISH)))]
      (case (or mode "default")
        ("default" "local") (with "EEE MMM d HH:mm:ss yyyy Z")
        ("iso" "iso8601") (with "yyyy-MM-dd HH:mm:ss Z")
        ("iso-strict" "iso8601-strict") (.format time DateTimeFormatter/ISO_OFFSET_DATE_TIME)
        ("rfc" "rfc2822") (with "EEE, d MMM yyyy HH:mm:ss Z")
        "short" (with "yyyy-MM-dd")
        "unix" (str (.toEpochSecond time))
        "raw" (str (.toEpochSecond time) " +0000")
        "relative" (age date)
        (throw (ex-info (str "unknown date format " mode) {:exit 128 :date-format mode}))))))

(defn select
  "The commits of `repo/walk` that `git log` selects, lazily, in its order.

  Of a commit, `:touched?` tells whether it differs from a parent (or from
  nothing, for nil) in the paths asked for. If given, a merge that took these
  from one of its parents is left out, and so is what the other parents have.
  `:since` ends the walk at older commits; `:first-parent?` follows no others."
  [conn {:keys [touched? since exclude first-parent?] :as options}]
  (let [exclude (or exclude #{})
        parents (fn [commit]
                  (cond->> (:geschichte.commit/parents commit) first-parent? (take 1)))
        old? (fn [commit]
               (and since (when-let [date (repo/commit-date commit)]
                            (neg? (compare date since)))))
        ;; The filter below asks about a commit first, then the walk.
        known (volatile! {})
        judge (fn [commit]
                (let [id (:geschichte.commit/id commit)]
                  (or (@known id)
                      (let [parents (parents commit)
                            same-parents (filterv #(not (touched? commit %)) parents)
                            relevant? #(not (contains? exclude (:geschichte.commit/id %)))
                            relevant (filter relevant? parents)
                            judged {:selected? (cond
                                                 (empty? parents) (touched? commit nil)
                                                 (seq relevant) (not-any? relevant? same-parents)
                                                 :else (< (count same-parents) (count parents)))
                                    :follow (if-let [parent (first (filter relevant? same-parents))]
                                              [parent]
                                              parents)}]
                        (vswap! known assoc id judged)
                        judged))))
        follow (fn [commit]
                 (cond
                   (old? commit) []
                   (nil? touched?) (parents commit)
                   :else (let [{:keys [follow]} (judge commit)]
                           (vswap! known dissoc (:geschichte.commit/id commit))
                           follow)))]
    (->> (repo/walk conn (assoc options :follow follow :exclude exclude))
         (filter (fn [commit]
                   (and (not (old? commit))
                        (or (nil? touched?) (:selected? (judge commit)))))))))
