(ns geschichte.merge-node-test
  "Merging without a JVM: planning reads commits and files asynchronously."
  (:refer-clojure :exclude [await])
  (:require [cljs.test :as test :refer-macros [deftest is testing]]
            [datahike.api :as d]
            [geschichte.async :as execution]
            [geschichte.budget :as budget]
            [geschichte.bytes :as bytes]
            [geschichte.merge :as merge]
            [geschichte.repo :as repo]
            [is.simm.partial-cps.async :refer [await] :refer-macros [async]]))

(defn- io [result] (execution/io-result result execution/default-opts))

(defn- text [conn path]
  (async (let [value (await (repo/read conn path))]
           (when value (bytes/decode-utf8 value)))))

(defn- commit! [conn message files]
  (async
   (doseq [[path content] files]
     (await (if content
              (repo/write! conn path (bytes/utf8 content))
              (repo/remove! conn path))))
   (await (repo/stage-all! conn))
   (:geschichte.commit/id (await (repo/commit! conn {:message message})))))

(defn- failure
  "The `ex-data` of the error that `computation` ends with."
  [computation]
  (async (try (await computation) nil
              (catch :default error (ex-data error)))))

(defn- run-with-repository [done f]
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? true :commit-graph? true}]
    ((async
      (await (io (d/create-database cfg)))
      (let [conn (await (io (d/connect cfg {:sync? false})))]
        (await (repo/init! conn))
        (await (f conn))
        (d/release conn)
        (await (io (d/delete-database cfg)))))
     (fn [_] (done))
     (fn [error] (is false (str "Node merge test failed: " (.-stack error))) (done)))))

(deftest node-merge
  (test/async
   done
   (run-with-repository
    done
    (fn [conn]
      (async
       (let [base (await (commit! conn "base" {"f" "a\nb\nc\nd\ne\n" "g" "g\n" "gone" "x\n" "keep" "k\n"}))
             _ (await (repo/branch! conn "feature"))
             ours (await (commit! conn "ours" {"f" "A\nb\nc\nd\ne\n" "ours" "o\n"}))
             _ (await (repo/checkout! conn "feature"))
             theirs (await (commit! conn "theirs" {"f" "a\nb\nc\nd\nE\n" "theirs" "t\n" "gone" nil}))
             _ (await (repo/checkout! conn "main"))]
         (testing "edits to different lines of a file are combined"
           (let [plan (await (merge/plan conn ours theirs))]
             (is (= base (:base plan) (merge/merge-base conn ours theirs)))
             (is (:clean? plan))
             (is (= #{"f"} (:merged plan))))
           (is (= #{"f"} (set (keys (:conflicts (await (merge/plan conn ours theirs {:merge-content? false}))))))))
         (testing "a budget gives the same plan and stops an oversized one"
           (let [{:keys [limits timeout-ms]} (merge/recommended-budget-policy)
                 limited (fn [limits] (budget/create {:limits limits :timeout-ms timeout-ms}))]
             (is (= (await (merge/plan conn ours theirs))
                    (await (merge/plan conn ours theirs {:merge-budget (limited limits)}))))
             (is (some? (await (failure (merge/plan conn ours theirs
                                                    {:merge-budget (limited (assoc limits :tree-entries 2))})))))))
         (testing "a file in the way is not overwritten"
           (await (repo/write! conn "theirs" (bytes/utf8 "mine\n")))
           (is (= {:type ::repo/local-changes :local [] :untracked ["theirs"] :directories []}
                  (await (failure (merge/prepare! conn ours theirs)))))
           (is (nil? (repo/pending-merge conn)))
           (await (repo/remove! conn "theirs")))
         (testing "other local changes stay"
           (await (repo/write! conn "keep" (bytes/utf8 "mine\n")))
           (is (:prepared? (await (merge/prepare! conn ours theirs {:message "Both"}))))
           (is (= "A\nb\nc\nd\nE\n" (await (text conn "f"))))
           (is (nil? (await (text conn "gone"))))
           (let [commit (await (repo/commit! conn {}))]
             (is (= "Both" (:geschichte.commit/message commit)))
             (is (= [ours theirs]
                    (map :geschichte.commit/id
                         (:geschichte.commit/parents
                          (repo/commit-by-id conn (:geschichte.commit/id commit)))))))
           (is (= ["keep"] (:unstaged (await (repo/status conn)))))
           (is (= "mine\n" (await (text conn "keep"))))))
       (testing "a fast-forward keeps local changes"
         (let [head (:geschichte.commit/id (repo/head-commit conn))]
           (await (repo/restore-paths! conn ["keep"]))
           (await (repo/checkout! conn "feature"))
           (await (repo/write! conn "keep" (bytes/utf8 "mine\n")))
           (let [feature (:geschichte.commit/id (repo/head-commit conn))]
             (is (= :fast-forward (:kind (await (merge/plan conn feature head))))))
           (await (repo/fast-forward! conn head))
           (is (= head (:geschichte.commit/id (repo/head-commit conn))))
           (is (= "o\n" (await (text conn "ours"))))
           (is (= ["keep"] (:unstaged (await (repo/status conn))))))))))))

(deftest node-conflicted-merge
  (test/async
   done
   (run-with-repository
    done
    (fn [conn]
      (async
       (await (commit! conn "base" {"f" "a\nold\n" "bin" "\u0000"}))
       (await (repo/branch! conn "feature"))
       (let [ours (await (commit! conn "ours" {"f" "a\nours\n" "bin" "\u0000ours"}))
             ours-tree (await (repo/tree-at conn ours))
             _ (await (repo/checkout! conn "feature"))
             theirs (await (commit! conn "theirs" {"f" "a\ntheirs\n" "bin" "\u0000theirs"}))
             _ (await (repo/checkout! conn "main"))
             opts {:keep-conflicts? true :message "Both" :labels {:theirs "feature"}}]
         (is (= #{"f" "bin"} (set (keys (:conflicts (await (merge/prepare! conn ours theirs)))))))
         (is (nil? (repo/pending-merge conn)))
         (let [open (:open (await (merge/prepare! conn ours theirs opts)))]
           (is (= [["bin" :binary] ["f" nil]] (map (juxt :path :unmarked) open))))
         (is (= "a\n<<<<<<< HEAD\nours\n=======\ntheirs\n>>>>>>> feature\n" (await (text conn "f"))))
         (is (= :both-modified (get-in (repo/unmerged conn) ["f" :kind])))
         (is (= ["bin" "f"] (:unmerged (await (repo/status conn)))))
         (await (repo/abort-merge! conn))
         (is (nil? (repo/pending-merge conn)))
         (is (= ours-tree (repo/worktree conn)))
         (await (merge/prepare! conn ours theirs opts))
         (await (repo/checkout-side! conn ["bin" "f"] :theirs))
         (await (repo/stage! conn ["bin" "f"]))
         (let [commit (await (repo/commit! conn {}))]
           (is (= "a\ntheirs\n" (await (text conn "f"))))
           (is (= "Both" (:geschichte.commit/message commit)))
           (is (= 2 (count (:geschichte.commit/parents commit)))))))))))
