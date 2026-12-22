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

(defn apply-pull!
  "Apply an already-fetched result with explicit `:ff-only` or `:merge` policy.
  Optional :branch selects the remote source branch, independently of :ref,
  the local destination. A missing selected branch never falls back to HEAD.
  Ancestry is decided from exact Git objects before worktree mutation."
  ([conn remote fetched] (apply-pull! conn remote fetched nil))
  ([conn remote fetched {:keys [policy ref object-store branch]
                         :or {policy :ff-only} :as opts}]
   (when-not (:clean? (repo/status conn))
     (throw (ex-info "Pull requires a clean worktree and index"
                     {:pull/status :local-changes :status (repo/status conn)})))
   (let [remote-head (fetched-head fetched branch)
         remote-oid (:oid remote-head)
         current-ref (repo/current-ref conn)
         current (repo/head-commit conn)
         current-id (:geschichte.commit/id current)]
     (when-not remote-oid
       (throw (ex-info "Fetched remote has no branch tip" {:remote remote})))
     (if-not current
       (assoc (checkout-fetched! conn fetched (assoc opts :oid remote-oid
                                                     :ref (or ref current-ref)))
              :pull/status :initialized)
       (let [current-oid (ensure-current-oid! conn object-store current opts)]
         (cond
           (= current-oid remote-oid)
           {:pull/status :up-to-date :oid current-oid}

           (git-ancestor? conn object-store current-oid remote-oid opts)
           (assoc (checkout/materialize! conn remote-oid
                                         (assoc opts :ref (or ref current-ref)))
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
                 temporary-ref (str "refs/pull/" remote)
                 remote-commit
                 (checkout/materialize! conn remote-oid (assoc opts :ref temporary-ref))
                 remote-id (:commit remote-commit)]
             (repo/checkout! conn current-ref)
             (assoc (merge/prepare! conn current-id remote-id)
                    :pull/status :merge-prepared
                    :from current-oid :to remote-oid))

           :else
           (throw (ex-info "Unsupported pull policy" {:policy policy}))))))))
