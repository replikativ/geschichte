(ns geschichte.git.upload-pack
  "Server side of protocol v2's `fetch`, after Git's `upload-pack.c`.

  As with Git, a client may ask for any stored object by its OID, whether or
  not a ref leads to it. Partial clones are not supported."
  (:require [clojure.string :as str]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.shallow :as shallow]
            [geschichte.git.store :as store])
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
                (= "deepen" limit) (assoc result :depth number)
                (= "deepen-since" limit) (assoc result :since number)
                (flags line) (update result :flags conj line)
                :else (protocol/refuse! (str "unexpected line: '" line "'")))))
          {:wants [] :haves [] :shallows [] :excluded [] :flags #{}} arguments))

(defn- sideband
  "An OutputStream that sends what is written to it as packets of `band`.
  Flushing sends a packet that is not full yet."
  ^OutputStream [^OutputStream out band]
  (let [packet (byte-array pkt/max-packet-length)
        start 5
        length (int-array [start])
        send! (fn []
                (let [end (aget length 0)]
                  (when (> end start)
                    (System/arraycopy (.getBytes (format "%04x" end) "US-ASCII") 0 packet 0 4)
                    (.write out packet 0 end)
                    (aset length 0 start))))]
    (aset packet 4 (byte band))
    (proxy [OutputStream] []
      (write
        ([value]
         (if (bytes? value)
           (.write ^OutputStream this ^bytes value 0 (alength ^bytes value))
           (.write ^OutputStream this (byte-array [(unchecked-byte value)]) 0 1)))
        ([value offset count]
         (loop [offset (int offset) remaining (int count)]
           (when (pos? remaining)
             (let [position (aget length 0)
                   taken (min remaining (- (alength packet) position))]
               (System/arraycopy value offset packet position taken)
               (aset length 0 (+ position taken))
               (when (= (alength packet) (aget length 0)) (send!))
               (recur (+ offset taken) (- remaining taken)))))))
      (flush [] (send!) (.flush out)))))

(defn- say! [out band ^String message]
  (doto (sideband out band)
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
     :shallow (into (set shallows) added)
     :opened opened
     :parents (into [] (mapcat #(:parents (reachable/commit object-store %))) opened)}))

(defn- send-pack!
  "Write the pack of `wants` for a receiver with the `common` commits."
  [object-store {:keys [wants common shallow flags]} ^OutputStream out]
  (try
    (let [{:keys [oids known?]} (reachable/missing object-store wants common shallow)
          oids (if (flags "include-tag")
                 (let [sent (into #{} oids)]
                   (into (vec oids)
                         (comp (filter (comp sent :oid)) (mapcat :tags))
                         (ls-refs/annotated-tags object-store)))
                 oids)
          pack (sideband out 1)]
      (when-not (flags "no-progress")
        (say! out 2 (str "Enumerating objects: " (count oids) ", done.\n")))
      (pack-write/write! object-store oids pack
                         {:ofs-delta? (contains? flags "ofs-delta")
                          :known (if (flags "thin-pack") known? (constantly false))})
      (.flush pack)
      (.write out ^bytes pkt/flush)
      (.flush out))
    (catch Throwable error
      (try
        (say! out 3 "aborting due to possible repository corruption on the remote side.")
        (catch IOException _ nil)) ; the client is gone
      (throw error))))

(defn command
  "Answer a `fetch` request with its `arguments`. When a pack is due, `:write!`
  sends it to an OutputStream after the `:frames`."
  [object-store arguments]
  (let [{:keys [wants haves shallows flags] :as request} (parse-arguments arguments)
        stored (store/locate object-store (into #{} (concat wants haves shallows)))
        _ (when-let [oid (first (remove stored wants))]
            (protocol/refuse! (str "upload-pack: not our ref " oid)))
        ;; Shallow commits of other repositories say nothing about this one.
        shallows (into [] (comp (filter stored) (distinct)) shallows)
        _ (when-let [oid (first (remove #(= :commit (:geschichte.git.object/type (stored %)))
                                        shallows))]
            (protocol/refuse! (str "upload-pack: invalid shallow object " oid)))
        {:keys [common held oldest]}
        (reachable/common-haves object-store (filter stored haves))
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
            (shallow-info object-store (assoc request :shallows shallows))]
        {:frames (concat acknowledgments (when ready? ["ready\n" :delimiter])
                         lines ["packfile\n"])
         :write! (partial send-pack! object-store
                          {:wants (into wants parents) :common (into common opened)
                           :shallow shallow :flags flags})}))))
