(ns geschichte.git.receive-pack-server
  "Server side of `git push`, after Git's `receive-pack.c`.

  A received pack stays invisible until every object the new refs need has been
  found and the host has allowed the updates. The refs then move in a single
  transaction. A ref that cannot move does not keep the others from doing so,
  unless the client asked for `--atomic`.

  Pushed commits are recorded without their files, which are loaded when they
  are first read. Only the branch that is checked out here is updated with its
  files, as in `workspace/publish!`."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.object :as object]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.workspace :as workspace])
  (:import [java.io ByteArrayOutputStream FilterInputStream InputStream IOException]))

(def ^:private zero-oid (apply str (repeat 40 "0")))

(def ^:private capabilities
  "report-status report-status-v2 delete-refs side-band-64k quiet atomic ofs-delta push-options object-format=sha1 agent=geschichte")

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

(defn- read-push-options! [input]
  (loop [options []]
    (let [frame (pkt/read-frame! input)]
      (cond
        (bytes? frame) (recur (conj options (str/replace (pkt/text frame) #"\n$" "")))
        (= :flush frame) options
        :else (malformed! "The push options do not end")))))

(defn read-commands!
  "Read the ref updates that precede the pack: `:updates` with `:ref`, `:old`
  and `:new`, where nil means no such ref, the client's `:capabilities`, and
  the `:push-options` if there are any. `:shallow?` tells that its history is
  cut."
  [input]
  (loop [result {:updates [] :capabilities #{}}]
    (let [frame (pkt/read-frame! input)]
      (cond
        (contains? #{nil :flush} frame)
        (if (and (= :flush frame) (contains? (:capabilities result) "push-options"))
          (assoc result :push-options (read-push-options! input))
          result)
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
            (str/starts-with? line "shallow ") (recur (assoc result :shallow? true))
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
                 (assoc update :kind kind :object-store object-store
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
  [object-store authorize known updates {:keys [shallow?]}]
  (let [unconnected (unconnected object-store known (into #{} (keep :new) updates))
        times (frequencies (map :ref updates))]
    (mapv (fn [{:keys [ref new] :as update}]
            (if-let [error (cond
                             (< 1 (times ref)) "multiple updates for one ref"
                             (contains? unconnected new) (if shallow?
                                                           "shallow update not allowed"
                                                           "missing necessary objects")
                             :else (refusal #(check! object-store authorize update)))]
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
  [object-store authorize input updates {:keys [max-pack-bytes atomic? on-received] :as opts}]
  (let [known (into [] (map :oid) (vals (ls-refs/served-refs object-store (constantly true))))
        checked (volatile! nil)
        check! (fn [object-store]
                 (vreset! checked (check-updates! object-store authorize known updates opts))
                 (when (if atomic? (some :error @checked) (every? :error @checked))
                   (throw (ex-info "Nothing of the push is wanted" {:type ::nothing-to-store}))))]
    (try
      (if (and input (some :new updates))
        (store/import-pack-stream! object-store (limited input max-pack-bytes) {:verify check!
                                                                                :phase-fn (fn [{:keys [phase event]}]
                                                                                            (when (and on-received (= [:receive-pack :complete] [phase event]))
                                                                                              (on-received)))})
        (check! object-store))
      {:updates @checked}
      (catch clojure.lang.ExceptionInfo error
        (cond
          (= ::nothing-to-store (:type (ex-data error))) {:updates @checked}
          @checked (throw error) ; the pack was fine
          :else {:unpack-error (ex-message error)}))
      (catch IOException error {:unpack-error (or (ex-message error) "the pack ends early")}))))

;; Moving refs. Each attempt reads the repository and changes it only if nothing
;; of what it depends on has changed in between.

(def ^:private attempts 20)

(def ^:private atomic-failure "atomic push failure")

(defn- refs-state
  "What moving refs depends on. Other transactions, such as those of an index
  being built, do not get in the way."
  [db]
  [(query/current-ref db) (workspace/headless? db) (query/refs db)
   (into {} (map (fn [{:keys [e v]}]
                   [v (:v (first (d/datoms db :eavt e :geschichte.git.ref/oid)))]))
         (d/datoms db :aevt :geschichte.git.ref/name))])

(defn- guarded-tx [db state tx-data]
  (when-not (= state (refs-state db))
    (throw (ex-info "Repository changed while updating a ref" {:type ::stale})))
  tx-data)

(defn- stale? [error]
  (some #(#{::stale ::workspace/stale-publication ::workspace/stale-publication-ref}
          (:type (ex-data %)))
        (take-while some? (iterate ex-cause error))))

(defn- names-in-the-way?
  "Whether `ref` is a directory of another name, or the other way round."
  [names ref]
  (or (some #(contains? names (subs ref 0 %))
            (keep-indexed (fn [index char] (when (= \/ char) index)) ref))
      (some-> (first (subseq names >= (str ref "/"))) (str/starts-with? (str ref "/")))))

(defn- against-refs
  "Add an `:error` to each of `updates` that does not fit the present refs, or
  `:done?` when nothing is left to do."
  [{:keys [conn] :as object-store} updates]
  (let [db @conn
        current-ref (repo/current-ref conn)
        wanted (into #{} (comp (remove :error) (map :ref)) updates)
        current (ls-refs/served-refs object-store wanted)]
    (first
     (reduce
      (fn [[updates names] {:keys [ref old new error] :as update}]
        (let [now (:oid (current ref))
              error (or error
                        (cond
                          (and (nil? new) (= ref current-ref)) "deletion of the current branch prohibited"
                          (and new (names-in-the-way? names ref)) "refname conflict"
                          (= old now) nil
                          (and (nil? new) (nil? now)) nil ; Git only warns about this
                          (nil? old) "reference already exists"
                          (nil? now) "reference does not exist"
                          :else "incorrect old value provided"))]
          [(conj updates (cond-> update
                           error (assoc :error error)
                           (and (nil? error) (= new now)) (assoc :done? true)))
           (cond error names new (conj names ref) :else (disj names ref))]))
      [[] (into (sorted-set) (ls-refs/names db))]
      updates))))

(defn- refs-tx
  "Move refs of which none is checked out. `ids` are the commits by OID."
  [db ids updates]
  (into (schema/missing-ref-connection (schema/installed db))
        (mapcat (fn [{:keys [ref new]}]
                  (let [branch? (str/starts-with? ref "refs/heads/")]
                    (concat
                     (for [attribute (when-not (and new branch?)
                                       [:geschichte.ref/name :geschichte.git.ref/name])
                           {:keys [e]} (d/datoms db :avet attribute ref)]
                       [:db/retractEntity e])
                     (cond
                       (nil? new) nil
                       branch? [{:geschichte.ref/name ref
                                 :geschichte.ref/target {:geschichte.commit/id (ids new)}}]
                       ;; Tags are kept as fetched ones are, since they may
                       ;; name any object.
                       :else [{:db/id (str "pushed " ref)
                               :geschichte.git.ref/name ref
                               :geschichte.git.ref/source ref
                               :geschichte.git.ref/oid new
                               :geschichte.git.ref/connected new}])))))
        updates))

(def ^:private checkout-reasons
  {:uncommitted-changes "Working directory has uncommitted changes"
   :untracked-files "Working directory has untracked files in the way"
   :pending-merge "Working directory has a merge in progress"})

(defn- move-refs!
  "Carry out the `updates` that fit the refs as they are, in one transaction.
  `checkout` is nil, or the prepared `:workspace` with the `:commit` for the
  checked-out branch `:ref`. Returns the updates, or :stale."
  [{:keys [conn] :as object-store} updates atomic? checkout]
  (locking object-store ; pushes to one server need not race
    (let [checkpoint (d/commit-id @conn)
          state (refs-state @conn)
          updates (against-refs object-store updates)
          due (if (and atomic? (some :error updates))
                []
                (into [] (remove (some-fn :error :done?)) updates))
          here (first (filter #(= (:ref checkout) (:ref %)) due))
          others (into [] (remove #{here}) due)
          {:keys [ids tx]} (checkout/history-tx
                            conn object-store
                            (into #{} (comp (filter #(str/starts-with? (:ref %) "refs/heads/")) (keep :new))
                                  others))
          tx (when (seq others) (into tx (refs-tx @conn ids others)))]
      (try
        (cond
          ;; A checkout took place since the workspace was prepared, or not.
          (and (not (workspace/headless? @conn))
               (some #(= (repo/current-ref conn) (:ref %)) others)) :stale
          here (do (workspace/publish! conn (:workspace checkout)
                                       {:ref (:ref here) :commit (:commit checkout)
                                        :force? true :create? true
                                        :expected-checkpoint checkpoint :tx-data tx})
                   updates)
          (seq tx) (do (d/transact conn [[:db.fn/call guarded-tx state tx]]) updates)
          :else updates)
        (catch clojure.lang.ExceptionInfo error
          (cond
            (stale? error) :stale
            ;; Without this ref the others can still move.
            (= ::workspace/checkout-in-the-way (:type (ex-data error)))
            (move-refs! object-store
                        (mapv #(cond-> %
                                 (= (:ref here) (:ref %))
                                 (assoc :error (checkout-reasons (:reason (ex-data error)))))
                              updates)
                        atomic? nil)
            :else (throw error)))))))

(defn- settle
  "Say why updates did not happen that would have been possible by themselves."
  [updates atomic?]
  (let [failed? (and atomic? (some :error updates))]
    (mapv #(cond-> (dissoc % :done?)
             (and failed? (not (:error %))) (assoc :error atomic-failure))
          updates)))

(defn- commit-id!
  "The Geschichte commit for `oid`, with its files, in the workspace `child`."
  [{:keys [cache]} child ref oid]
  (let [{:geschichte.commit/keys [id snapshot]}
        (when-let [eid (:e (first (d/datoms @child :avet :geschichte.commit/git-oid oid)))]
          (d/pull @child [:geschichte.commit/id :geschichte.commit/snapshot] eid))]
    (if snapshot
      id
      (with-open [^java.io.Closeable objects (store/open child {:cache cache})]
        (:commit (checkout/materialize! child oid {:ref ref :force? true :from-head? true
                                                   :object-store objects}))))))

(defn- with-checkout!
  "Call `(f updates checkout)`, see `move-refs!`, with the files of the
  checked-out branch prepared if one of `updates` moves it."
  [{:keys [conn] :as object-store} updates f]
  (let [current (when-not (workspace/headless? @conn) (repo/current-ref conn))
        {:keys [ref new]} (first (filter #(and (= current (:ref %)) (:new %) (not (:error %))) updates))]
    (if-not ref
      (f updates nil)
      (checkout/with-workspace!
        conn
        (fn [child]
          (let [commit (volatile! nil)
                error (refusal #(try (vreset! commit (commit-id! object-store child ref new))
                                     (catch clojure.lang.ExceptionInfo error
                                       (refuse! (str "cannot check out: " (ex-message error))))))]
            (if error
              (f (mapv #(cond-> % (= ref (:ref %)) (assoc :error error)) updates) nil)
              (f updates {:workspace child :ref ref :commit @commit}))))))))

(defn- execute!
  "Make the `updates` without an `:error`, and add one to those that failed."
  [object-store updates atomic?]
  (loop [attempt 1]
    (let [outcome (if (and atomic? (some :error updates))
                    updates
                    (with-checkout! object-store updates
                      (fn [updates checkout]
                        ;; What was prepared stays good while HEAD does.
                        (loop [attempt 1]
                          (let [outcome (move-refs! object-store updates atomic? checkout)]
                            (if (and (= :stale outcome) (< attempt attempts))
                              (recur (inc attempt))
                              outcome))))))]
      (cond
        (not= :stale outcome) (settle outcome atomic?)
        (< attempt 3) (recur (inc attempt))
        :else (mapv #(cond-> % (not (:error %))
                             (assoc :error "the repository is being changed by others; try again"))
                    updates)))))

(defn- lines
  "What the host says to the client, a string or several, without characters
  that would control the terminal of whoever pushes."
  [message]
  (into []
        (comp (filter string?) (mapcat str/split-lines) (map #(str/replace % #"[\p{Cntrl}\u0080-\u009f]" " ")))
        (if (sequential? message) message [message])))

(defn- report
  "What became of the push, in the form the client asked for. Git shows each
  line of `message` after \"remote: \"."
  ^bytes [capabilities unpack-error updates message]
  (let [content (pkt/encode
                 (concat [(str "unpack " (or (some-> unpack-error (str/replace #"\s+" " ")) "ok") "\n")]
                         (map (fn [{:keys [ref error]}]
                                (if error (str "ng " ref " " error "\n") (str "ok " ref "\n")))
                              updates)
                         [:flush]))
        out (ByteArrayOutputStream.)
        report? (some capabilities ["report-status" "report-status-v2"])]
    (if (capabilities "side-band-64k")
      (do (doseq [line (lines message)]
            (doto (pkt/sideband out 2)
              (.write (.getBytes (str line "\n") "UTF-8"))
              (.flush)))
          (when report?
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
  `:atomic?`         makes all updates or none.

  All updates are made in one transaction. Returns `:updates` in the given order; those
  that were refused have the reason as `:error`. If the pack was unusable, its
  error is also returned as `:unpack-error`."
  ([object-store updates] (update-refs! object-store updates nil))
  ([object-store updates {:keys [pack authorize atomic?] :or {authorize (constantly true)} :as opts}]
   (let [{:keys [unpack-error] checked :updates}
         (unpack! object-store authorize pack updates opts)]
     (if unpack-error
       {:unpack-error unpack-error
        :updates (mapv #(assoc % :error "unpacker error") updates)}
       (let [order (sort-by (comp some? :new) checked) ; deletions first, as Git does
             results (into {} (map (juxt :ref identity)) (execute! object-store order atomic?))]
         {:updates (mapv (comp results :ref) checked)})))))

(defn- tell!
  "Tell the host what was pushed, and return what it says to the client. What it
  makes of it cannot fail the push."
  [on-push updates push-options]
  (when-let [made (seq (remove :error updates))]
    (try (on-push (cond-> {:updates (vec made)} (seq push-options) (assoc :push-options push-options)))
         (catch Throwable error
           (let [thread (Thread/currentThread)]
             (.uncaughtException (.getUncaughtExceptionHandler thread) thread error)
             nil)))))

(defn receive!
  "Carry out the push that `input` holds, and return the bytes to answer with.

  `authorize` is called for every ref update, before anything is published, with
  its `:ref`, `:kind` (`:create`, `:update` or `:delete`), `:old` and `:new`
  OIDs, whether a branch update is a `:fast-forward?`, and `:push-options`, the
  strings given with `git push -o`, if there are any. The `:object-store` it gets
  has the pushed objects, too, so that it can look at the files, but only until it
  returns. Only the result `true` allows the update; a string is the reason given
  to the client.
  `:max-pack-bytes` limits the size of the pack. `:on-received` is called once
  all of `input` has been read, if there is a pack in it, and if the client
  understands `pkt-line/keep-alive`. `:on-push` is called with the `:updates`
  that were made and the `:push-options`, after them and before the client hears of
  it: it should not take long. A string that it returns, or several, are shown to
  whoever pushes."
  ^bytes [object-store input authorize {:keys [on-push] :as opts}]
  (let [{:keys [updates capabilities push-options shallow?]} (read-commands! input)]
    (if (empty? updates)
      (byte-array 0)
      (let [{:keys [unpack-error updates]}
            (update-refs! object-store updates (assoc (cond-> opts
                                                        (not (contains? capabilities "side-band-64k")) (dissoc :on-received))
                                                      :pack input :shallow? shallow?
                                                      :atomic? (contains? capabilities "atomic")
                                                      :authorize #(authorize (cond-> % (seq push-options) (assoc :push-options push-options)))))]
        (report capabilities unpack-error updates
                (when on-push (tell! on-push updates push-options)))))))
