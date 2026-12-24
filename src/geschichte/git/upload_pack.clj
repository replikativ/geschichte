(ns geschichte.git.upload-pack
  "Serving fetches, after Git's `upload-pack.c`: the `fetch` command of protocol
  v2, and all of the older versions 0 and 1, which libraries such as libgit2 and
  go-git still speak.

  As with Git's protocol v2, a client may ask for any stored object by its OID,
  whether or not a ref leads to it."
  (:require [clojure.string :as str]
            [geschichte.git.list-objects-filter :as filter]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.shallow :as shallow]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.io IOException OutputStream]))

(def ^:private flags
  #{"thin-pack" "ofs-delta" "no-progress" "include-tag" "done" "wait-for-done"
    "deepen-relative"})

(def ^:private infinite-depth
  "What `git fetch --unshallow` asks for."
  0x7fffffff)

(defn- parse-arguments [arguments]
  (reduce (fn [result line]
            (let [[_ kind oid] (re-matches #"(want|have|shallow) (.*)" line)
                  [_ limit value] (re-matches #"(deepen|deepen-since|deepen-not) (.*)" line)
                  number (when (re-matches #"\d{1,18}" (or value "")) (parse-long value))]
              (cond
                (and kind (not (re-matches #"[0-9a-fA-F]{40}" oid)))
                (protocol/refuse! (str "upload-pack: expected to get oid, not '" line "'"))
                (= "want" kind) (update result :wants conj (str/lower-case oid))
                (= "have" kind) (update result :haves conj (str/lower-case oid))
                (= "shallow" kind) (update result :shallows conj (str/lower-case oid))
                (= "deepen-not" limit) (update result :excluded conj value)
                (and limit (not (some-> number pos?)))
                (protocol/refuse! (str "upload-pack: invalid " limit ": " line))
                (str/starts-with? line "filter ")
                (assoc result :filter (filter/parse (subs line (count "filter "))))
                (= "deepen" limit) (assoc result :depth number)
                (= "deepen-since" limit) (assoc result :since number)
                (flags line) (update result :flags conj line)
                :else (protocol/refuse! (str "unexpected line: '" line "'")))))
          {:wants [] :haves [] :shallows [] :excluded [] :flags #{}} arguments))

(defn- say! [out band ^String message]
  (doto (pkt/sideband out band)
    (.write (.getBytes message "UTF-8"))
    (.flush)))

(defn- cut
  "Where the requested history ends, or nil when no limit was asked for."
  [object-store {:keys [wants shallows depth since excluded flags]}]
  (cond
    (and depth (or since (seq excluded)))
    (protocol/refuse! "upload-pack: deepen and deepen-since (or deepen-not) cannot be used together")

    (= infinite-depth depth) {:inside (set shallows) :shallow []}

    (and depth (flags "deepen-relative"))
    (if-let [current (shallow/current-depth object-store wants (set shallows))]
      (shallow/cut-at-depth object-store wants (+ current depth))
      {:inside #{} :shallow []})

    depth (shallow/cut-at-depth object-store wants depth)

    (or since (seq excluded))
    (or (shallow/cut-by
         object-store wants since
         (mapv (fn [name]
                 (let [[oid & others] (ls-refs/expand object-store name)]
                   (cond
                     (nil? oid) (protocol/refuse! (str "upload-pack: deepen-not is not a ref: " name))
                     others (protocol/refuse! (str "upload-pack: ambiguous deepen-not: " name))
                     :else oid)))
               excluded))
        (protocol/refuse! "no commits selected for shallow requests"))))

(defn- shallow-info
  "What the client has to change about its shallow commits, as `:lines`, and
  how that changes the pack: `:shallow` commits count as having no parents.
  Where history was cut and now goes on, the parents are wanted too."
  [object-store {:keys [shallows] :as request}]
  (let [{:keys [inside] :as cut} (cut object-store request)
        added (into [] (remove (set shallows)) (:shallow cut))
        opened (filterv #(contains? inside %) shallows)]
    {:lines (when (or cut (seq shallows))
              (concat ["shallow-info\n"]
                      (map #(str "shallow " %) added)
                      (map #(str "unshallow " %) opened)
                      [:delimiter]))
     :cut? (some? cut)
     :shallow (into (set shallows) added)
     :opened opened
     :parents (into [] (mapcat #(:parents (reachable/commit object-store %))) opened)}))

(defn- write-pack!
  "Write the pack of `wants` for a receiver with the `common` commits. `say!`
  is given messages about the progress."
  [object-store {:keys [wants common shallow flags filter]} out say!]
  (let [{:keys [oids known? named]} (reachable/missing object-store wants common shallow filter)
        oids (cond->> oids filter (filter/select object-store filter named))
        oids (if (flags "include-tag")
               (let [sent (into #{} oids)]
                 (into (vec oids)
                       (comp (clojure.core/filter (comp sent :oid)) (mapcat :tags))
                       (ls-refs/annotated-tags object-store)))
               oids)]
    (say! (str "Enumerating objects: " (count oids) ", done.\n"))
    (pack-write/write! object-store oids out
                       {:ofs-delta? (contains? flags "ofs-delta")
                        ;; A partial clone may lack files of the commits it has.
                        :known (if (and (flags "thin-pack") (not filter)) known? (constantly false))})))

(defn- send-pack!
  "Send a pack, see `write-pack!`, in the sideband."
  [object-store {:keys [flags] :as request} ^OutputStream out]
  (pkt/keep-alive
   out
   (fn [^OutputStream out]
     (try
       (let [pack (pkt/sideband out 1)]
         (write-pack! object-store request pack
                      (if (flags "no-progress") (constantly nil) #(say! out 2 %)))
         (.flush pack)
         (.write out ^bytes pkt/flush)
         (.flush out))
       (catch Throwable error
         (try
           (say! out 3 "aborting due to possible repository corruption on the remote side.")
           (catch IOException _ nil)) ; the client is gone
         (throw error))))))

(defn- check-objects
  "Refuse a request for objects that are not here, and forget what it says of
  shallow commits of other repositories."
  [object-store {:keys [wants haves shallows] :as request}]
  (let [stored (store/locate object-store (into #{} (concat wants haves shallows)))
        _ (when-let [oid (first (remove stored wants))]
            (protocol/refuse! (str "upload-pack: not our ref " oid)))
        shallows (into [] (comp (clojure.core/filter stored) (distinct)) shallows)]
    (when-let [oid (first (remove #(= :commit (:geschichte.git.object/type (stored %))) shallows))]
      (protocol/refuse! (str "upload-pack: invalid shallow object " oid)))
    (assoc request :shallows shallows :stored stored)))

(defn command
  "Answer a `fetch` request with its `arguments`. When a pack is due, `:write!`
  sends it to an OutputStream after the `:frames`."
  [object-store arguments]
  (let [{:keys [wants haves flags stored filter] :as request}
        (check-objects object-store (parse-arguments arguments))
        {:keys [common held oldest]}
        (reachable/common-haves object-store (clojure.core/filter stored haves))
        acknowledge? (and (seq haves) (not (flags "done")))
        ready? (and acknowledge? (seq common) (not (flags "wait-for-done"))
                    (reachable/all-reach? object-store wants held oldest))
        acknowledgments (when acknowledge?
                          (cons "acknowledgments\n"
                                (or (seq (map #(str "ACK " % "\n") common)) ["NAK\n"])))]
    (cond
      (and (empty? wants) (not (flags "wait-for-done"))) {:frames []}
      (and acknowledge? (not ready?)) {:frames (concat acknowledgments [:flush])}
      :else
      (let [{:keys [lines shallow opened parents]}
            (shallow-info object-store request)]
        {:frames (concat acknowledgments (when ready? ["ready\n" :delimiter])
                         lines ["packfile\n"])
         :write! (partial send-pack! object-store
                          {:wants (into wants parents) :common (into common opened)
                           :shallow shallow :flags flags :filter filter})}))))

;; Versions 0 and 1

(def ^:private old-capabilities
  (str "multi_ack thin-pack side-band-64k ofs-delta shallow deepen-since deepen-not"
       " deepen-relative no-progress include-tag multi_ack_detailed"
       " allow-tip-sha1-in-want allow-reachable-sha1-in-want no-done"))

(defn advertisement
  "The bytes that tell a client of protocol v0 the served refs."
  ^bytes [{:keys [conn] :as object-store}]
  (let [refs (ls-refs/served-refs object-store (constantly true))
        target (repo/current-ref conn)
        head (get refs target)
        capabilities (str old-capabilities (when head (str " symref=HEAD:" target))
                          " filter object-format=sha1 agent=geschichte")
        lines (concat
               (when head [(str (:oid head) " HEAD")])
               (mapcat (fn [[name {:keys [oid type]}]]
                         (cons (str oid " " name)
                               (when (= :tag type)
                                 (when-let [{:keys [oid]} (reachable/peel-stored object-store oid)]
                                   [(str oid " " name "^{}")]))))
                       refs))
        [line & others] (or (seq lines) [(str (apply str (repeat 40 "0")) " capabilities^{}")])]
    (pkt/encode (concat [(str line "\u0000" capabilities "\n")] (map #(str % "\n") others) [:flush]))))

(defn- read-lines!
  "The lines up to a flush packet or the end of `input`, which is `:end?`."
  [input]
  (loop [lines []]
    (let [frame (pkt/read-frame! input)]
      (if (bytes? frame)
        (recur (conj lines (str/replace (pkt/text frame) #"\n$" "")))
        {:lines lines :end? (nil? frame)}))))

(defn- acknowledge
  "Answer what a client of protocol v0 says it has, after Git's
  `get_common_commits`. Returns `:frames`, and whether the pack is `:due`."
  [object-store {:keys [wants haves stored flags done?]}]
  (let [mode (cond (flags "multi_ack_detailed") :detailed (flags "multi_ack") :multiple)
        {:keys [held oldest]} (reachable/common-haves object-store (clojure.core/filter stored haves))
        ready? (delay (and (seq held) (reachable/all-reach? object-store wants held oldest)))
        ack (fn [oid & [status]] (str "ACK " oid (when status (str " " status)) "\n"))
        {:keys [frames last-common sent-ready?]}
        (reduce (fn [{:keys [last-common] :as result} oid]
                  (cond
                    (stored oid)
                    (cond-> (assoc result :last-common oid)
                      (or mode (nil? last-common))
                      (update :frames conj (ack oid (case mode :detailed "common" :multiple "continue" nil))))
                    (and mode (not done?) @ready?)
                    (cond-> (update result :frames conj (ack oid (if (= :detailed mode) "ready" "continue")))
                      (= :detailed mode) (assoc :sent-ready? true))
                    :else result))
                {:frames []} haves)
        ready-now? (and (not done?) (= :detailed mode) last-common (not sent-ready?) @ready?)
        frames (cond-> frames ready-now? (conj (ack last-common "ready")))]
    (cond
      done? {:due true
             :frames (cond-> frames
                       (nil? last-common) (conj "NAK\n")
                       (and mode last-common) (conj (ack last-common)))}
      :else
      (let [due? (boolean (and (flags "no-done") last-common (or sent-ready? ready-now?)))]
        {:due due?
         :frames (cond-> frames
                   (or mode (nil? last-common)) (conj "NAK\n")
                   due? (conj (ack last-common)))}))))

(defn read-request!
  "Read one HTTP request of protocol v0 or v1: its `:needs` as lines, and what
  the client says it `:has`. Everything it said before is said again each time.
  It is `:done?` negotiating, or may only want to know about its `:needs`."
  [input]
  (let [{needs :lines end? :end?} (read-lines! input)
        said (when-not end? (read-lines! input))]
    (loop [{:keys [lines end?] :as section} said has []]
      (let [has (into has (remove #{"done"}) lines)
            done? (boolean (some #{"done"} lines))]
        (if (or done? end? (nil? section))
          {:needs needs :has has :done? done?
           ;; A client that says nothing more reads only where history is cut.
           :needs-only? (or (nil? said) (= {:lines [] :end? true} said))}
          (recur (read-lines! input) has))))))

(defn- parse-needs [lines]
  (let [features (into #{}
                       (comp (keep #(second (re-matches #"want [0-9a-fA-F]{40} ?(.*)" %)))
                             (mapcat #(str/split % #" ")))
                       lines)
        needs (parse-arguments (map #(str/replace % #"^(want [0-9a-fA-F]{40}).*" "$1") lines))]
    (when (and (:filter needs) (not (features "filter")))
      (protocol/refuse! "upload-pack: filtering capability not negotiated"))
    (assoc needs :flags features)))

(defn- parse-haves [lines]
  (mapv #(or (some-> (re-matches #"have ([0-9a-fA-F]{40})" %) second str/lower-case)
             (protocol/refuse! (str "upload-pack: expected SHA1 list, got '" % "'")))
        lines))

(defn respond
  "Answer a request that `read-request!` returned. Returns `:frames` and
  `:write!` as `command` does."
  [object-store {:keys [needs has done? needs-only?]}]
  (try
    (let [needs (parse-needs needs)]
      (if (empty? (:wants needs))
        {:frames []}
        (let [{:keys [haves stored flags wants] :as request}
              (check-objects object-store (assoc needs :done? done? :haves (parse-haves has)))
              {:keys [lines cut? shallow opened parents]} (shallow-info object-store request)
              cuts (when cut? (concat (remove #{"shallow-info\n" :delimiter} lines) [:flush]))]
          (if needs-only?
            {:frames cuts}
            (let [{:keys [frames due]} (acknowledge object-store request)
                  common (:common (reachable/common-haves
                                   object-store (clojure.core/filter stored haves)))
                  request (assoc request :wants (into wants parents) :common (into common opened)
                                 :shallow shallow)]
              (cond-> {:frames (concat cuts frames)}
                due (assoc :write! (if (flags "side-band-64k")
                                     (partial send-pack! object-store request)
                                     (fn [^OutputStream out]
                                       (write-pack! object-store request out (constantly nil))
                                       (.flush out))))))))))
    (catch clojure.lang.ExceptionInfo error
      (if (= ::protocol/refused (:type (ex-data error)))
        {:frames [(str "ERR " (ex-message error))]}
        (throw error)))))
