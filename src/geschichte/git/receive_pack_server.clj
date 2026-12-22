(ns geschichte.git.receive-pack-server
  "Server side of `git push`, after Git's `receive-pack.c`.

  A received pack stays invisible until every object the new refs need has been
  found and the host has allowed the updates. A branch then moves as in
  `workspace/publish!`, together with the files of a clean checkout. Each ref
  is updated on its own; pushes with `--atomic` are not supported."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.workspace :as workspace])
  (:import [java.io ByteArrayOutputStream FilterInputStream InputStream IOException]))

(def ^:private zero-oid (apply str (repeat 40 "0")))

(def ^:private capabilities
  "report-status report-status-v2 delete-refs side-band-64k quiet ofs-delta object-format=sha1 agent=geschichte")

(defn advertisement
  "The bytes that tell a client the served refs before it pushes."
  ^bytes [object-store]
  (let [refs (or (seq (map (fn [[name {:keys [oid]}]] (str oid " " name))
                           (ls-refs/served-refs object-store (constantly true))))
                 [(str zero-oid " capabilities^{}")])]
    (pkt/encode (concat [(str (first refs) "\u0000" capabilities "\n")]
                        (map #(str % "\n") (rest refs))
                        [:flush]))))

(defn- malformed! [message]
  (throw (ex-info message {:type ::malformed-request})))

(defn read-commands!
  "Read the ref updates that precede the pack: `:updates` with `:ref`, `:old`
  and `:new`, where nil means no such ref, and the client's `:capabilities`."
  [input]
  (loop [result {:updates [] :capabilities #{}}]
    (let [frame (pkt/read-frame! input)]
      (cond
        (contains? #{nil :flush} frame) result
        (keyword? frame) (malformed! "Unexpected packet before the end of the commands")
        :else
        (let [[line features] (str/split (str/replace (pkt/text frame) #"\n$" "") #"\u0000" 2)
              result (cond-> result
                       features (update :capabilities into (str/split (str/trim features) #" +")))
              [_ old new ref] (re-matches #"([0-9a-f]{40}) ([0-9a-f]{40}) (.+)" line)
              oid #(when-not (= zero-oid %) %)]
          (cond
            ;; Whether the client's history is cut does not matter: what the
            ;; new refs need has to be here in any case.
            (str/starts-with? line "shallow ") (recur result)
            (nil? ref) (malformed! (str "Expected old/new/ref, got '" line "'"))
            :else (recur (update result :updates conj
                                 {:ref ref :old (oid old) :new (oid new)}))))))))

(defn- valid-ref-name?
  "Git's `check-ref-format`, for names below refs/."
  [name]
  (and (re-matches #"refs(/[^/]+)+" name)
       (not (re-find #"[\u0000-\u0020\u007f~^:?*\[\\]|\.\.|@\{|/\.|\.lock(/|$)|\.$" name))))

(defn- refuse! [reason]
  (throw (ex-info reason {:type ::refused})))

(defn- refusal
  "Run `f`. Returns nil, or the reason why it refused."
  [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo error
         (if (= ::refused (:type (ex-data error))) (ex-message error) (throw error)))))

(defn- check!
  "Refuse an update that could not be made whatever the state of the refs.
  `object-store` already holds the pushed objects."
  [{:keys [conn] :as object-store} authorize {:keys [ref old new] :as update}]
  (when-not (valid-ref-name? ref) (refuse! "funny refname"))
  (when-not (re-find #"^refs/(heads|tags)/" ref)
    (refuse! (if new "deny updating a hidden ref" "deny deleting a hidden ref")))
  (when (and (nil? new) (= ref (repo/current-ref conn)))
    (refuse! "deletion of the current branch prohibited"))
  (let [branch? (str/starts-with? ref "refs/heads/")
        _ (when (and new branch? (not= :commit (store/stored-type object-store new)))
            (refuse! "invalid new value provided"))
        kind (cond (nil? new) :delete old :update :else :create)
        verdict (authorize
                 (assoc update :kind kind
                        :fast-forward?
                        (boolean (and branch? (= :update kind)
                                      (= :commit (store/stored-type object-store old))
                                      (reachable/ancestor? object-store old new)))))]
    (when-not (true? verdict)
      (refuse! (if (string? verdict) (str/replace verdict #"\s+" " ") "hook declined")))))

(defn- unconnected
  "The OIDs among `tips` that need objects which are not stored. Whatever a
  ref led to before the push is taken to be complete, as Git does."
  [{:keys [conn] :as object-store} known tips]
  (let [known (into (:connected (store/ref-connections conn)) known)]
    (if (reachable/connected? object-store tips known)
      #{}
      (into #{} (remove #(reachable/connected? object-store [%] known)) tips))))

(defn- check-updates!
  "Add an `:error` to every update that is refused."
  [object-store authorize known updates]
  (let [unconnected (unconnected object-store known (into #{} (keep :new) updates))]
    (mapv (fn [{:keys [new] :as update}]
            (if-let [error (if (contains? unconnected new)
                             "missing necessary objects"
                             (refusal #(check! object-store authorize update)))]
              (assoc update :error error)
              update))
          updates)))

(defn- limited ^InputStream [^InputStream input maximum]
  (let [remaining (volatile! maximum)
        count! (fn [n]
                 (when (and (pos? n) (neg? (vswap! remaining - n)))
                   (throw (ex-info "pack exceeds maximum allowed size" {:maximum maximum})))
                 n)]
    (if-not maximum
      input
      (proxy [FilterInputStream] [input]
        (read
          ([] (let [value (.read input)] (when-not (neg? value) (count! 1)) value))
          ([target] (int (count! (.read input ^bytes target))))
          ([target offset length]
           (int (count! (.read input ^bytes target (int offset) (int length))))))))))

(defn- unpack!
  "Store the pack that `input` holds, if there is one, unless nothing in it is
  wanted. Returns the checked `:updates`, or the reason for an unusable pack as
  `:unpack-error`."
  [object-store authorize input updates {:keys [max-pack-bytes]}]
  (let [known (into [] (map :oid) (vals (ls-refs/served-refs object-store (constantly true))))
        checked (volatile! nil)
        check! (fn [object-store]
                 (vreset! checked (check-updates! object-store authorize known updates))
                 (when (every? :error @checked)
                   (throw (ex-info "Every update was refused" {:type ::nothing-to-store}))))]
    (try
      (if (and input (some :new updates))
        (store/import-pack-stream! object-store (limited input max-pack-bytes) {:verify check!})
        (check! object-store))
      {:updates @checked}
      (catch clojure.lang.ExceptionInfo error
        (cond
          (= ::nothing-to-store (:type (ex-data error))) {:updates @checked}
          @checked (throw error) ; the pack was fine
          :else {:unpack-error (ex-message error)}))
      (catch IOException error {:unpack-error (or (ex-message error) "the pack ends early")}))))

;; Moving refs. Each attempt reads the repository and changes it only if no
;; other transaction came in between.

(def ^:private attempts 20)

(defn- guarded-tx [db checkpoint tx-data]
  (when-not (= checkpoint (d/commit-id db))
    (throw (ex-info "Repository changed while updating a ref" {:type ::stale})))
  tx-data)

(defn- stale? [error]
  (some #(#{::stale ::workspace/stale-publication ::workspace/stale-publication-ref}
          (:type (ex-data %)))
        (take-while some? (iterate ex-cause error))))

(defn- move-ref!
  "Call `(move! checkpoint current)` once `current`, the OID that `ref` has at
  `checkpoint`, is the `old` one the client expects."
  [{:keys [conn] :as object-store} {:keys [ref old new]} move!]
  (loop [attempt 1]
    (let [outcome (locking object-store ; pushes to one server need not race
                    (let [checkpoint (d/commit-id @conn)
                          names (ls-refs/names @conn)
                          current (:oid (get (ls-refs/served-refs object-store #{ref}) ref))]
                      (cond
                        (and new (some #(or (str/starts-with? % (str ref "/"))
                                            (str/starts-with? ref (str % "/")))
                                       names))
                        (refuse! "refname conflict")
                        (= old current) (try (when-not (= new current) (move! checkpoint)) :done
                                             (catch clojure.lang.ExceptionInfo error
                                               (if (stale? error) :stale (throw error))))
                        (and (nil? new) (nil? current)) :done ; Git only warns about this
                        (nil? old) (refuse! "reference already exists")
                        (nil? current) (refuse! "reference does not exist")
                        :else (refuse! "incorrect old value provided"))))]
      (when (= :stale outcome)
        (if (< attempt attempts)
          (recur (inc attempt))
          (refuse! "the repository is being changed by others; try again"))))))

(defn- retract-ref-tx [db ref]
  (for [attribute [:geschichte.ref/name :geschichte.git.ref/name]
        {:keys [e]} (d/datoms db :avet attribute ref)]
    [:db/retractEntity e]))

(defn- delete-ref! [{:keys [conn] :as object-store} {:keys [ref] :as update}]
  (move-ref! object-store update
             (fn [checkpoint]
               (when (= ref (repo/current-ref conn))
                 (refuse! "deletion of the current branch prohibited"))
               (d/transact conn [[:db.fn/call guarded-tx checkpoint
                                  (vec (retract-ref-tx @conn ref))]]))))

(defn- update-tag!
  "Tags are kept as fetched ones are, since they may name any object."
  [{:keys [conn] :as object-store} {:keys [ref new] :as update}]
  (move-ref! object-store update
             (fn [checkpoint]
               (d/transact conn [[:db.fn/call guarded-tx checkpoint
                                  (into (schema/missing-ref-connection (d/schema @conn))
                                        (concat (retract-ref-tx @conn ref)
                                                [{:db/id -1
                                                  :geschichte.git.ref/name ref
                                                  :geschichte.git.ref/source ref
                                                  :geschichte.git.ref/oid new
                                                  :geschichte.git.ref/connected new}]))]]))))

(defn- commit-id!
  "The Geschichte commit for `oid`, with its files, in the workspace `child`."
  [{:keys [cache]} child ref oid]
  (let [{:geschichte.commit/keys [id snapshot]}
        (when-let [eid (:e (first (d/datoms @child :avet :geschichte.commit/git-oid oid)))]
          (d/pull @child [:geschichte.commit/id :geschichte.commit/snapshot] eid))]
    (if snapshot
      id
      (with-open [objects (store/open child {:cache cache})]
        (:commit (checkout/materialize! child oid {:ref ref :force? true :from-head? true
                                                   :object-store objects}))))))

(def ^:private checkout-reasons
  {:uncommitted-changes "Working directory has uncommitted changes"
   :untracked-files "Working directory has untracked files in the way"
   :pending-merge "Working directory has a merge in progress"})

(defn- update-branch! [{:keys [conn] :as object-store} {:keys [ref new] :as update}]
  (checkout/with-workspace!
    conn
    (fn [child]
      (let [commit-id (try (commit-id! object-store child ref new)
                           (catch clojure.lang.ExceptionInfo error
                             (refuse! (str "cannot check out: " (ex-message error)))))]
        (move-ref! object-store update
                   (fn [checkpoint]
                     (try
                       (workspace/publish! conn child {:ref ref :commit commit-id
                                                       :force? true :create? true
                                                       :expected-checkpoint checkpoint})
                       (catch clojure.lang.ExceptionInfo error
                         (if (= ::workspace/checkout-in-the-way (:type (ex-data error)))
                           (refuse! (checkout-reasons (:reason (ex-data error))))
                           (throw error))))))))))

(defn- execute! [object-store {:keys [ref new error] :as update}]
  (if-let [error (or error
                     (refusal #(cond
                                 (nil? new) (delete-ref! object-store update)
                                 (str/starts-with? ref "refs/tags/") (update-tag! object-store update)
                                 :else (update-branch! object-store update))))]
    (assoc update :error error)
    update))

(defn- report
  "What became of the push, in the form the client asked for."
  ^bytes [capabilities unpack-error updates]
  (let [content (pkt/encode
                 (concat [(str "unpack " (or (some-> unpack-error (str/replace #"\s+" " ")) "ok") "\n")]
                         (map (fn [{:keys [ref error]}]
                                (if error (str "ng " ref " " error "\n") (str "ok " ref "\n")))
                              updates)
                         [:flush]))
        out (ByteArrayOutputStream.)
        report? (some capabilities ["report-status" "report-status-v2"])]
    (if (capabilities "side-band-64k")
      (do (when report?
            (doto (pkt/sideband out 1) (.write content) (.flush)))
          (.write out ^bytes pkt/flush))
      (when report? (.write out content)))
    (.toByteArray out)))

(defn update-refs!
  "Carry out ref updates that did not come as a `git push`, for example a bundle
  another peer sent, under the same rules. `updates` are maps of `:ref`, `:old`
  and `:new` OIDs, where nil means no such ref. Options:

  `:pack`            an `InputStream` with the objects the new refs need, which
                     may be a thin pack; without it they must be stored already.
  `:authorize`       called for every update, see `receive!`. All are allowed
                     by default, also those that are no fast-forward.
  `:max-pack-bytes`  limits the size of the pack.

  Each update is made on its own. Returns `:updates` in the given order; those
  that were refused have the reason as `:error`. If the pack was unusable, its
  error is also returned as `:unpack-error`."
  ([object-store updates] (update-refs! object-store updates nil))
  ([object-store updates {:keys [pack authorize] :or {authorize (constantly true)} :as opts}]
   (let [{:keys [unpack-error] checked :updates}
         (unpack! object-store authorize pack updates opts)]
     (if unpack-error
       {:unpack-error unpack-error
        :updates (mapv #(assoc % :error "unpacker error") updates)}
       (let [order (sort-by (comp some? :new) checked) ; deletions first, as Git does
             results (into {} (map (fn [update] [(:ref update) (execute! object-store update)])) order)]
         {:updates (mapv (comp results :ref) checked)})))))

(defn receive!
  "Carry out the push that `input` holds, and return the bytes to answer with.

  `authorize` is called for every ref update, before anything is stored, with
  its `:ref`, `:kind` (`:create`, `:update` or `:delete`), `:old` and `:new`
  OIDs and whether a branch update is a `:fast-forward?`. Only the result
  `true` allows it; a string is the reason given to the client.
  `:max-pack-bytes` limits the size of the pack."
  ^bytes [object-store input authorize opts]
  (let [{:keys [updates capabilities]} (read-commands! input)]
    (if (empty? updates)
      (byte-array 0)
      (let [{:keys [unpack-error updates]}
            (update-refs! object-store updates (assoc opts :pack input :authorize authorize))]
        (report capabilities unpack-error updates)))))
