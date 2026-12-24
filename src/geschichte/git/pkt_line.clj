(ns geschichte.git.pkt-line
  "Strict byte-preserving implementation of Git's pkt-line framing."
  (:refer-clojure :exclude [flush])
  (:require [geschichte.git.object :as object])
  (:import [java.io EOFException IOException InputStream OutputStream]
           [java.util Arrays]))

(def max-packet-length 65520)
(def max-payload-length (- max-packet-length 4))

(defn data
  "Encode one data packet. Payload may be bytes or a UTF-8 string."
  ^bytes [payload]
  (let [payload (if (string? payload) (object/utf8 payload) payload)
        length (+ 4 (alength ^bytes payload))]
    (when (> length max-packet-length)
      (throw (ex-info "Git pkt-line payload is too large"
                      {:payload-length (alength ^bytes payload)
                       :maximum max-payload-length})))
    (object/concat-bytes (object/utf8 (format "%04x" length)) payload)))

(def flush (object/utf8 "0000"))
(def delimiter (object/utf8 "0001"))
(def response-end (object/utf8 "0002"))

(def ^:private keep-alive-packet (byte-array [48 48 48 53 1])) ; "0005", band 1

(defn encode
  "Encode frames. A frame is a string/byte-array or :flush/:delimiter/:response-end."
  ^bytes [frames]
  (apply object/concat-bytes
         (map (fn [frame]
                (case frame
                  :flush flush
                  :delimiter delimiter
                  :response-end response-end
                  (data frame)))
              frames)))

(defn decode
  "Decode all frames from a byte array, preserving data payload bytes."
  [^bytes bytes]
  (let [limit (alength bytes)]
    (loop [position 0 frames []]
      (if (= position limit)
        frames
        (let [_ (when (> (+ position 4) limit)
                  (throw (ex-info "Truncated pkt-line header"
                                  {:position position})))
              header (String. bytes (int position) 4 "US-ASCII")
              length (int (try (Integer/parseInt header 16)
                               (catch NumberFormatException error
                                 (throw (ex-info "Invalid pkt-line length"
                                                 {:position position :header header}
                                                 error)))))]
          (case length
            0 (recur (+ position 4) (conj frames :flush))
            1 (recur (+ position 4) (conj frames :delimiter))
            2 (recur (+ position 4) (conj frames :response-end))
            3 (throw (ex-info "Reserved pkt-line length" {:position position}))
            (let [_ (when (< length 4)
                      (throw (ex-info "Invalid pkt-line length"
                                      {:position position :length length})))
                  _ (when (> (+ position length) limit)
                      (throw (ex-info "Truncated pkt-line payload"
                                      {:position position :length length
                                       :available (- limit position)})))
                  payload (Arrays/copyOfRange bytes (int (+ position 4))
                                              (int (+ position length)))]
              (recur (long (+ position length)) (conj frames payload)))))))))

(defn text
  "Decode a data-frame byte array as UTF-8."
  [frame]
  (when (bytes? frame) (String. ^bytes frame "UTF-8")))

(defn- read-exactly [^InputStream input length]
  (let [bytes (.readNBytes input length)]
    (when-not (= length (alength bytes))
      (throw (EOFException. (str "Truncated pkt-line: wanted " length
                                 " bytes, got " (alength bytes)))))
    bytes))

(defn read-frame!
  "Read one frame from an InputStream. Returns nil on clean EOF."
  [^InputStream input]
  (let [first-byte (.read input)]
    (when-not (= -1 first-byte)
      (let [^bytes header-rest (read-exactly input 3)
            header (byte-array [(unchecked-byte first-byte)
                                (aget header-rest 0)
                                (aget header-rest 1)
                                (aget header-rest 2)])
            header-text (String. header "US-ASCII")
            length (int (try (Integer/parseInt header-text 16)
                             (catch NumberFormatException error
                               (throw (ex-info "Invalid pkt-line length"
                                               {:header header-text} error)))))]
        (case length
          0 :flush
          1 :delimiter
          2 :response-end
          3 (throw (ex-info "Reserved pkt-line length" {}))
          (do
            (when (< length 4)
              (throw (ex-info "Invalid pkt-line length" {:length length})))
            (read-exactly input (- length 4))))))))

(def ^:private keep-alive-ms 5000)

(defn keep-alive
  "Call `(f out)` with an OutputStream that sends an empty packet of the
  sideband whenever `out` was silent for five seconds, as Git does, so that no
  one takes the connection for dead."
  [^OutputStream out f]
  (let [done (promise)
        interval (long keep-alive-ms)
        last-write (atom (System/nanoTime))
        guarded (proxy [OutputStream] []
                  (write
                    ([value]
                     (locking out
                       (if (bytes? value) (.write out ^bytes value) (.write out (int value)))
                       (reset! last-write (System/nanoTime))))
                    ([value offset length]
                     (locking out
                       (.write out ^bytes value (int offset) (int length))
                       (reset! last-write (System/nanoTime)))))
                  (flush [] (locking out (.flush out))))
        silent-ms #(quot (- (System/nanoTime) (long @last-write)) 1000000)
        say-something! (fn []
                         (locking out
                           (try
                             (when-not (or (realized? done) (< (silent-ms) interval))
                               (.write out ^bytes keep-alive-packet)
                               (.flush out)
                               (reset! last-write (System/nanoTime)))
                             true
                             (catch IOException _ false)))) ; `f` will notice
        watch (fn []
                (when (and (= ::silent (deref done (max 1 (- interval (silent-ms))) ::silent))
                           (say-something!))
                  (recur)))]
    (doto (Thread. ^Runnable watch "geschichte-keep-alive") (.setDaemon true) (.start))
    (try (f guarded)
         (finally (locking out (deliver done true))))))

(defn read-through-flush!
  "Read frames through and including the next flush packet."
  [input]
  (loop [frames []]
    (let [frame (read-frame! input)]
      (cond
        (nil? frame) (throw (EOFException. "EOF before pkt-line flush"))
        (= :flush frame) (conj frames frame)
        :else (recur (conj frames frame))))))

(defn sideband
  "An OutputStream that sends what is written to it as packets of `band`.
  Flushing sends a packet that is not full yet."
  ^OutputStream [^OutputStream out band]
  (let [packet (byte-array max-packet-length)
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
