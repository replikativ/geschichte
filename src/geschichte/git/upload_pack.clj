(ns geschichte.git.upload-pack
  "Server side of protocol v2's `fetch`, after Git's `upload-pack.c`.

  As with Git, a client may ask for any stored object by its OID, whether or
  not a ref leads to it. Shallow and partial clones are not supported."
  (:require [clojure.string :as str]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store])
  (:import [java.io IOException OutputStream]))

(def ^:private flags
  #{"thin-pack" "ofs-delta" "no-progress" "include-tag" "done" "wait-for-done"})

(defn- parse-arguments [arguments]
  (reduce (fn [result line]
            (let [[_ kind oid] (re-matches #"(want|have) (.*)" line)]
              (cond
                (and kind (not (re-matches #"[0-9a-fA-F]{40}" oid)))
                (protocol/refuse! (str "upload-pack: expected to get oid, not '" line "'"))
                (= "want" kind) (update result :wants conj (str/lower-case oid))
                (= "have" kind) (update result :haves conj (str/lower-case oid))
                (flags line) (update result :flags conj line)
                :else (protocol/refuse! (str "unexpected line: '" line "'")))))
          {:wants [] :haves [] :flags #{}} arguments))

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

(defn- send-pack!
  "Write the pack of `wants` for a receiver with the `common` commits."
  [object-store {:keys [wants common flags]} ^OutputStream out]
  (try
    (let [{:keys [oids known?]} (reachable/missing object-store wants common)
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
  (let [{:keys [wants haves flags] :as request} (parse-arguments arguments)
        stored (store/locate object-store (into #{} (concat wants haves)))
        _ (when-let [oid (first (remove stored wants))]
            (protocol/refuse! (str "upload-pack: not our ref " oid)))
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
      :else {:frames (concat acknowledgments (when ready? ["ready\n" :delimiter])
                             ["packfile\n"])
             :write! (partial send-pack! object-store (assoc request :common common))})))
