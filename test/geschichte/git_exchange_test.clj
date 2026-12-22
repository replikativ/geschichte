(ns geschichte.git-exchange-test
  "Two repositories exchanging commits as packs, and reading what they got."
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.command :as command]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack-server :as server]
            [geschichte.git.store :as store]
            [geschichte.merge :as merge]
            [geschichte.repo :as repo]
            [geschichte.workspace :as workspace])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]))

(defn- with-repository [f]
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
                :keep-history? true :commit-graph? true}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try
        (repo/init! conn)
        (with-open [objects (store/open conn)] (f conn objects))
        (finally (d/release conn) (d/delete-database config))))))

(defn- commit! [conn path content]
  (repo/write! conn path (.getBytes ^String content "UTF-8"))
  (repo/stage-all! conn)
  (:geschichte.commit/id (repo/commit! conn {:message (str "Write " path)
                                             :author "Ada <ada@example.org>"})))

(defn- text [conn tree-source path]
  (when-let [entry (get (repo/tree conn tree-source) path)]
    (String. ^bytes (repo/read-entry conn entry tree-source) "UTF-8")))

(defn- oid [objects ref] (get-in (ls-refs/served-refs objects #{ref}) [ref :oid]))

(defn- bundle
  "The objects of `tip` that a holder of `have` lacks."
  [objects tip have]
  (let [out (ByteArrayOutputStream.)
        {:keys [oids known?]} (reachable/missing objects [tip] (if have [have] []))]
    (pack-write/write! objects oids out {:known known?})
    (ByteArrayInputStream. (.toByteArray out))))

(def ^:private main "refs/heads/main")
(def ^:private topic "refs/heads/topic")

(defn- send!
  "Send `main` of one repository to the ref of another. Returns the new OID."
  [from to ref]
  (let [tip (oid from main) old (oid to ref) base (oid to main)
        {[{:keys [error]}] :updates}
        (server/update-refs! to [{:ref ref :old old :new tip}] {:pack (bundle from tip base)})]
    (is (nil? error))
    tip))

(defn- snapshots [conn]
  (map (comp some? :geschichte.commit/snapshot) (repo/log conn)))

(deftest bundles
  (with-repository
    (fn [ours our-objects]
      (with-repository
        (fn [theirs their-objects]
          (commit! ours "a.txt" "one")
          (let [first-tip (send! our-objects their-objects main)]
            (is (= "one" (text theirs :head "a.txt")))
            (commit! theirs "b.txt" "two")
            (let [tip (oid their-objects main)
                  thin (bundle their-objects tip first-tip)
                  update {:ref topic :old nil :new tip}]
              (testing "are refused with a reason, and then leave nothing behind"
                (is (= {:updates [(assoc update :error "no")]}
                       (server/update-refs! our-objects [update]
                                            {:pack thin :authorize (constantly "no")})))
                (is (nil? (store/stored-type our-objects tip)))
                (is (= "missing necessary objects"
                       (:error (first (:updates (server/update-refs! our-objects [update]))))))
                (let [{:keys [unpack-error updates]}
                      (server/update-refs!
                       our-objects [update]
                       {:pack (ByteArrayInputStream. (.getBytes "no pack at all, only text"))})]
                  (is (string? unpack-error))
                  (is (= [(assoc update :error "unpacker error")] updates))))
              (testing "arrive"
                (is (= {:updates [update]}
                       (server/update-refs! our-objects [update] {:pack (bundle their-objects tip first-tip)})))
                (is (= tip (oid our-objects topic))))
              (testing "are not needed for what is stored already"
                (is (= {:updates [{:ref main :old first-tip :new tip} {:ref topic :old tip :new nil}]}
                       (server/update-refs! our-objects [{:ref main :old first-tip :new tip}
                                                         {:ref topic :old tip :new nil}])))
                (is (= "two" (text ours :head "b.txt")))
                (is (nil? (oid our-objects topic))))
              (testing "are refused when the ref moved meanwhile"
                (is (= "incorrect old value provided"
                       (:error (first (:updates (server/update-refs!
                                                 our-objects [{:ref main :old first-tip :new first-tip}]))))))))))))))

(deftest files-of-imported-commits-are-loaded-when-read
  (with-repository
    (fn [source source-objects]
      (doseq [content ["one" "two" "three"]] (commit! source "a.txt" content))
      (with-repository
        (fn [conn objects]
          (send! source-objects objects main)
          (is (= [true false false] (snapshots conn)))
          (repo/write! conn "a.txt" (.getBytes "edited"))
          (repo/stage-all! conn)
          (repo/write! conn "draft.txt" (.getBytes "draft"))
          (let [[_ second first] (map :geschichte.commit/id (repo/log conn))
                state (fn [] [(repo/status conn) (repo/refs conn) (repo/current-ref conn)
                              (repo/worktree conn)])
                before (state)]
            (is (= "one" (text conn first "a.txt")))
            (is (= [true false true] (snapshots conn)) "only the one asked for")
            (is (= ["a.txt"] (keys (repo/tree conn second))))
            (is (= before (state)) "nothing else changes")
            (is (= #{} (workspace/list conn)) "no temporary branch is left")
            (is (= (repo/commit-by-id conn first) (checkout/load-files! conn first))))
          (testing "a mere database value cannot be written to"
            (let [missing (random-uuid)]
              (is (= {:commit missing}
                     (try (repo/tree conn missing) (catch clojure.lang.ExceptionInfo e (ex-data e))))))))))))

(deftest merging-with-an-imported-base
  (with-repository
    (fn [theirs their-objects]
      (commit! theirs "a.txt" "one")
      (with-repository
        (fn [ours our-objects]
          ;; Both go on from the first commit, which never was a branch tip here.
          (commit! theirs "b.txt" "two")
          (let [base (oid their-objects main)]
            (commit! theirs "c.txt" "three")
            (send! their-objects our-objects main)
            (with-repository
              (fn [other other-objects]
                (is (= [{:ref main :old nil :new base}]
                       (:updates (server/update-refs! other-objects [{:ref main :old nil :new base}]
                                                      {:pack (bundle their-objects base nil)}))))
                (commit! other "b.txt" "changed")
                (send! other-objects our-objects topic))))
          (let [refs (repo/refs ours)
                plan (merge/plan ours (refs main) (refs topic))]
            (is (= :merge (:kind plan)))
            (is (:clean? plan))
            (is (= #{"a.txt" "b.txt" "c.txt"} (set (keys (:tree plan)))))))))))

(deftest fetched-refs-can-be-merged
  (with-repository
    (fn [source source-objects]
      (commit! source "a.txt" "one")
      (with-repository
        (fn [conn objects]
          (let [first-tip (send! source-objects objects main)]
            (commit! source "b.txt" "two")
            (let [tip (oid source-objects main)]
              (store/import-pack-stream! objects (bundle source-objects tip first-tip)
                                         {:remote "origin" :refs [{:ref main :oid tip}]})
              (is (= {:exit 0 :stderr ""}
                     (select-keys (command/execute {:conn conn :config (atom {})} ["merge" "origin/main"]) [:exit :stderr])))
              (is (= "two" (text conn :head "b.txt")))
              (is (= tip (oid objects main))))))))))
