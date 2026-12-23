(ns geschichte.git.client
  "Transport-neutral Git client composition. HTTP, SSH, and local-process
  transports exchange request/response bytes at this boundary."
  (:require [geschichte.git.budget :as budget]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.object :as object]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.project :as project]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack :as receive]
            [geschichte.git.store :as store]
            [geschichte.merge :as merge]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayOutputStream]))

(defn ingest-fetch!
  "Extract and import the pack from a protocol-v2 fetch response."
  ([conn response] (ingest-fetch! conn response nil))
  ([conn response opts]
   (budget/charge! (:import-budget opts) :response-bytes (alength ^bytes response))
   (let [{:keys [pack progress]} (protocol/parse-fetch-response response)
         imported (store/import-pack! (or (:object-store opts) conn) pack opts)]
     (assoc imported :progress progress))))

(defn ingest-fetch-stream!
  "Incrementally demultiplex and import a protocol-v2 fetch response stream."
  ([conn input] (ingest-fetch-stream! conn input nil))
  ([conn input opts]
   (store/import-pack-producer!
    (or (:object-store opts) conn)
    (fn [write!]
      (protocol/consume-fetch-response! (budget/input-stream input (:import-budget opts)) write! opts))
    opts)))

(defn ingest-ls-refs!
  "Parse and store an ls-refs response under a remote name."
  [conn remote response]
  (let [refs (protocol/parse-ls-refs response)]
    (store/record-refs! conn remote refs)
    refs))

(defn- require-fast-forward!
  "`objects` are those of a projection that is not stored."
  [object-store ref old new objects]
  (let [refuse! (fn [reason message]
                  (throw (ex-info (str "Refusing to update " ref ": " message)
                                  {:type ::not-fast-forward :reason reason
                                   :ref ref :old old :new new})))]
    (cond
      (contains? objects old) nil
      (or objects (not (store/stored? object-store old)))
      (refuse! :unknown-remote-commit
               "the remote has commits that are not here; fetch first, or force")
      (not (reachable/ancestor? object-store old new))
      (refuse! :diverged
               "it would discard commits on the remote; merge them first, or force"))))

(defn- connected-refs!
  "OIDs from which everything reachable is stored: the recorded Git refs and
  the Git form of local branches. Refs recorded by older versions, or without
  a check, are checked here once."
  [conn object-store]
  (let [{:keys [connected unchecked]} (store/ref-connections conn)
        stored (into {} (filter #(store/stored? object-store (val %))) unchecked)
        complete (if (reachable/connected? object-store (vals stored) connected)
                   stored
                   (into {} (filter #(reachable/connected? object-store [(val %)] connected))
                         stored))
        _ (store/mark-connected! conn complete)
        connected (into connected (vals complete))
        local (into [] (comp (keep #(:geschichte.commit/git-oid (repo/commit-by-id conn %)))
                             (distinct)
                             (remove connected)
                             (filter #(store/stored? object-store %)))
                    (keep val (repo/refs conn)))]
    (into connected
          (filter #(reachable/connected? object-store [%] connected))
          local)))

(defn plan-fetch
  "Decide what to ask a server that advertises `refs`.

  `:haves` are the caller's, or else derived from the refs held here. With
  `:up-to-date?` everything is stored already and nothing needs fetching.
  `:import-opts` make the import check, before it publishes anything, that the
  new refs do not lack any object.

  Budgeted fetches do none of this: their work must stay within the budget, so
  the caller supplies `:haves` and the refs are recorded unchecked."
  [conn object-store refs {:keys [haves import-budget] :as opts}]
  (let [wants (into [] (comp (keep :oid) (distinct)) refs)]
    (if (or import-budget (not-every? #(= 40 (count %)) wants))
      {:wants wants :haves haves :import-opts opts}
      (let [connected (connected-refs! conn object-store)
            derived? (nil? haves)]
        {;; Naming a held tag again would make the server send it again.
         :wants (into [] (remove connected) wants)
         :haves (if derived? (reachable/landmarks object-store connected) haves)
         ;; Deltas against held objects are safe only if they really are held.
         :options (cond-> ["ofs-delta"] derived? (conj "thin-pack"))
         :up-to-date? (and (every? #(store/stored? object-store %) wants)
                           (reachable/connected? object-store wants connected))
         :import-opts
         (assoc opts :verify-refs
                (fn [object-store oids]
                  (try
                    (reachable/require-connected! object-store oids connected)
                    (catch clojure.lang.ExceptionInfo error
                      (throw (if (= ::reachable/missing-object (:type (ex-data error)))
                               (ex-info "The remote did not send all necessary objects"
                                        (assoc (ex-data error) :type ::incomplete-fetch) error)
                               error))))))}))))

(defn- selected-refs [refs opts]
  ;; A server can return more than the requested ls-refs prefixes.
  (if (contains? opts :exact-ref)
    (let [name (:exact-ref opts)
          matches (filterv #(= name (:ref %)) refs)]
      (when-not (and (string? name) (seq name) (= 1 (count matches)))
        (throw (ex-info "Expected exactly one advertised Git ref"
                        {:ref name :matches (count matches)})))
      matches)
    refs))

(defn fetch-refs!
  "Fetch what is missing of the advertised `refs` and record them under
  `remote`. `request-pack!` sends the request bytes and calls its second
  argument with the response stream. With :exact-ref, select one full ref
  name before planning wants or recording tracking refs. This does not
  filter extra objects a server might include in its pack."
  [conn remote refs capabilities opts request-pack!]
  (store/with-store
    (or (:object-store opts) conn)
    (fn [object-store]
      (let [refs (selected-refs refs opts)
            {:keys [wants haves options up-to-date? import-opts]}
            (when (some :oid refs) (plan-fetch conn object-store refs opts))]
        (cond
          (not-any? :oid refs)
          (do (budget/check! (:import-budget opts))
              (store/record-refs! conn remote refs)
              {:refs refs :objects 0 :persisted 0 :unborn? true})

          up-to-date?
          (do (store/record-refs! conn remote refs {:connected? true})
              {:refs refs :objects 0 :persisted 0 :unborn? false :up-to-date? true})

          :else
          (assoc (request-pack!
                  (protocol/fetch-request {:capabilities capabilities :wants wants
                                           :haves haves :options options})
                  #(ingest-fetch-stream!
                    conn % (assoc import-opts :object-store object-store
                                  :remote remote :refs refs)))
                 :refs refs :unborn? false))))))

(defn prepare-push
  "Build a receive-pack request that publishes a Geschichte commit. The caller
  sends `:request` through its chosen transport and parses the response with
  `receive-pack/parse-report`. `:up-to-date?` means there is nothing to send.

  Git objects of native commits are stored on the way, so each commit is
  projected once. `:remote-refs` are the advertised refs; only what is missing
  from their history is packed. `:remote-capabilities` are the advertised ones.

  Moving an existing ref must be a fast-forward unless `:force?`. The check
  needs the remote's commit, which therefore has to be fetched before.

  With `:project-options` the whole history is projected as they say, without
  storing it."
  [conn commit-id {:keys [old ref capabilities project-options object-store force?
                          remote-refs remote-capabilities]
                   :or {old receive/zero-oid
                        ref "refs/heads/main"
                        capabilities ["report-status" "object-format=sha1"]
                        remote-capabilities #{"ofs-delta"}}}]
  (if commit-id
    (store/with-store
      (or object-store conn)
      (fn [object-store]
        (let [{:keys [oid objects]}
              (if project-options
                (project/project conn commit-id
                                 (assoc project-options :object-store object-store))
                (project/persist-missing! conn object-store commit-id))]
          (if (= oid old)
            {:oid oid :objects 0 :pack-bytes 0 :up-to-date? true
             :request (pkt/encode [:flush])}
            (let [_ (when-not (or force? (= old receive/zero-oid))
                      (require-fast-forward! object-store ref old oid objects))
                  {:keys [oids known?]}
                  (if objects
                    {:oids (keys objects) :known? (constantly false)}
                    (reachable/missing object-store [oid] (cons old (vals remote-refs))))
                  out (ByteArrayOutputStream.)
                  written (pack-write/write!
                           object-store oids out
                           {:objects objects
                            :known (if (contains? remote-capabilities "no-thin")
                                     (constantly false) known?)
                            :ofs-delta? (contains? remote-capabilities "ofs-delta")})
                  packed (.toByteArray out)]
              {:oid oid
               :objects (:objects written)
               :pack-bytes (alength packed)
               :request
               (receive/request
                {:updates [{:old old :new oid :ref ref}]
                 :capabilities capabilities
                 :pack packed})})))))
    {:oid receive/zero-oid
     :objects 0
     :pack-bytes 0
     :request (receive/request
               {:updates [{:old old :new receive/zero-oid :ref ref}]
                :capabilities capabilities})}))

(defn checkout-fetched!
  "Materialize the fetched HEAD (or `:oid`) as a local Geschichte branch."
  ([conn fetched] (checkout-fetched! conn fetched nil))
  ([conn fetched {:keys [oid ref force? branch object-format object-store
                         history-materialization-limit] :as opts}]
   (let [head (some #(when (= "HEAD" (:ref %)) %) (:refs fetched))
         branch-ref (when branch (str "refs/heads/" branch))
         branch-head (when branch-ref
                       (some #(when (= branch-ref (:ref %)) %) (:refs fetched)))
         _ (when (and branch (nil? branch-head))
             (throw (ex-info (str "Remote branch " branch " not found")
                             {:branch branch :refs (:refs fetched)})))
         oid (or oid (:oid branch-head) (:oid head))
         source-ref (or branch-ref
                        (get-in head [:attributes :symref-target]))
         ref (or ref source-ref "refs/heads/main")]
     (when-not oid
       (throw (ex-info "Fetched repository has no checkout target"
                       {:refs (:refs fetched)})))
     (assoc (checkout/materialize! conn oid
                                   (assoc opts :ref ref :force? force?
                                          :object-format (or object-format :sha1)
                                          :object-store object-store
                                          :history-materialization-limit (or history-materialization-limit 2048)))
            :fetched fetched))))

(defn- fetched-head [fetched branch]
  (if branch
    (or (some #(when (= (str "refs/heads/" branch) (:ref %)) %) (:refs fetched))
        (throw (ex-info "Fetched remote branch is missing"
                        {:pull/status :missing-branch :branch branch})))
    (or (some #(when (= "HEAD" (:ref %)) %) (:refs fetched))
        (some #(when (.startsWith ^String (:ref %) "refs/heads/") %)
              (:refs fetched)))))

(defn- ensure-current-oid! [conn object-store commit opts]
  (store/with-store
    (or object-store conn)
    (fn [object-store]
      (let [id (:geschichte.commit/id commit)
            oid (:geschichte.commit/git-oid (repo/commit-by-id conn id))]
        (cond
          (and oid (or (:import-budget opts) (store/stored? object-store oid))) oid
          (:import-budget opts)
          (throw (ex-info "Budgeted pull requires an existing Git object identity for the local tip"
                          {:type ::unsupported-local-projection}))
          :else (:oid (project/persist-missing! conn object-store id)))))))

(defn- git-ancestor?
  [conn object-store ancestor descendant opts]
  (loop [pending [descendant] seen #{}]
    (budget/check! (:import-budget opts))
    (if-let [oid (peek pending)]
      (cond
        (= oid ancestor) true
        (seen oid) (recur (pop pending) seen)
        :else
        (let [_ (budget/charge! (:import-budget opts) :commit-visits 1)
              metadata (store/read-object (or object-store conn) oid opts)]
          (when-not (= :commit (:geschichte.git.object/type metadata))
            (throw (ex-info "Git ancestry requires a stored commit graph"
                            {:oid oid :type (:geschichte.git.object/type metadata)})))
          (let [parents (:parents
                         (object/parse-commit (:payload metadata)))]
            (recur (into (pop pending) parents) (conj seen oid)))))
      false)))

(defn- import-commit!
  "Record the fetched commit `oid` with its files, leaving refs, index and
  worktree as they are. Returns its id."
  [conn oid opts]
  (let [id (checkout/record-history! conn oid opts)]
    (checkout/load-files! conn id opts)
    id))

(defn- unless-overwriting
  "Call `f`; if local changes are in its way, say so as the pull's status."
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo error
         (throw (if (= ::repo/local-changes (:type (ex-data error)))
                  (ex-info (ex-message error)
                           (assoc (ex-data error) :pull/status :local-changes) error)
                  error)))))

(defn apply-pull!
  "Apply an already-fetched result with explicit `:ff-only` or `:merge` policy.
  Optional :branch selects the remote source branch, independently of :ref,
  the local destination. A missing selected branch never falls back to HEAD.
  Ancestry is decided from exact Git objects before worktree mutation.
  Local changes stay, as with `repo/fast-forward!` and `repo/prepare-merge!`,
  which refuse to overwrite any: `:pull/status` is `:local-changes` then. The first pull into an unborn branch needs a
  clean worktree."
  ([conn remote fetched] (apply-pull! conn remote fetched nil))
  ([conn remote fetched {:keys [policy ref object-store branch]
                         :or {policy :ff-only} :as opts}]
   (let [remote-head (fetched-head fetched branch)
         remote-oid (:oid remote-head)
         current-ref (repo/current-ref conn)
         current (repo/head-commit conn)
         current-id (:geschichte.commit/id current)
         status (repo/status conn)]
     (when-not remote-oid
       (throw (ex-info "Fetched remote has no branch tip" {:remote remote})))
     (when-not (or current (:clean? status))
       (throw (ex-info "Pull requires a clean worktree and index"
                       {:pull/status :local-changes :status status})))
     (if-not current
       (assoc (checkout-fetched! conn fetched (assoc opts :oid remote-oid
                                                     :ref (or ref current-ref)))
              :pull/status :initialized)
       (let [current-oid (ensure-current-oid! conn object-store current opts)]
         (cond
           (= current-oid remote-oid)
           {:pull/status :up-to-date :oid current-oid}

           (git-ancestor? conn object-store current-oid remote-oid opts)
           (assoc (if (or (:clean? status) (not= current-ref (or ref current-ref)))
                    (checkout/materialize! conn remote-oid
                                           (assoc opts :ref (or ref current-ref)))
                    (let [id (import-commit! conn remote-oid opts)]
                      (unless-overwriting #(repo/fast-forward! conn id))
                      {:commit id :git-oid remote-oid :ref current-ref}))
                  :pull/status :fast-forward
                  :from current-oid :to remote-oid)

           (git-ancestor? conn object-store remote-oid current-oid opts)
           {:pull/status :local-ahead :oid current-oid :remote remote-oid}

           (= policy :ff-only)
           (throw (ex-info "Pull is not a fast-forward"
                           {:current current-oid :remote remote-oid
                            :policy policy :pull/status :diverged}))

           (= policy :merge)
           (let [_ (when (:import-budget opts)
                     (throw (ex-info "Budgeted pull does not support divergent merge preparation"
                                     {:type ::unsupported-merge-policy})))
                 remote-id (import-commit! conn remote-oid opts)]
             (assoc (unless-overwriting #(merge/prepare! conn current-id remote-id))
                    :pull/status :merge-prepared
                    :from current-oid :to remote-oid))

           :else
           (throw (ex-info "Unsupported pull policy" {:policy policy}))))))))
