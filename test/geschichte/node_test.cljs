(ns geschichte.node-test
  (:require [cljs.test :as test]
            [geschichte.async-node-test]
            [geschichte.budget-test]
            [geschichte.merge.bounded-delta-test]
            [geschichte.merge.bounded-diff-test]
            [geschichte.chunk-test]
            [geschichte.content-node-test]
            [geschichte.content-range-node-test]
            [geschichte.diff-test]
            [geschichte.fs-node-test]
            [geschichte.ignore-node-test]
            [geschichte.git-object-test]
            [geschichte.git-pack-index-test]
            [geschichte.git-pkt-line-test]
            [geschichte.git-wire-test]
            [geschichte.lfs-pointer-test]
            [geschichte.merge-core-test]
            [geschichte.merge-node-test]
            [geschichte.merge.whitespace-test]
            [geschichte.merge.overlap-test]
            [geschichte.strict-utf8-test]
            [geschichte.budget-content-node-test]
            [geschichte.query-node-test]
            [geschichte.repo-node-test]
            [geschichte.tree-test]
            [geschichte.workspace-node-test]))

(defmethod test/report [::test/default :end-run-tests] [summary]
  (test/inc-report-counter! :test)
  (println (str "Node CLJS: " (:test summary) " tests, "
                (:pass summary) " passes, " (:fail summary) " failures, "
                (:error summary) " errors"))
  (.exit js/process (if (test/successful? summary) 0 1)))

(defn -main [& _]
  (test/run-tests 'geschichte.async-node-test
                  'geschichte.budget-test
                  'geschichte.merge.bounded-delta-test
                  'geschichte.merge.bounded-diff-test
                  'geschichte.chunk-test
                  'geschichte.content-node-test
                  'geschichte.content-range-node-test
                  'geschichte.diff-test
                  'geschichte.fs-node-test
                  'geschichte.ignore-node-test
                  'geschichte.git-object-test
                  'geschichte.git-pack-index-test
                  'geschichte.git-pkt-line-test
                  'geschichte.git-wire-test
                  'geschichte.lfs-pointer-test
                  'geschichte.merge-core-test
                  'geschichte.merge-node-test
                  'geschichte.merge.whitespace-test
                  'geschichte.merge.overlap-test
                  'geschichte.strict-utf8-test
                  'geschichte.budget-content-node-test
                  'geschichte.query-node-test
                  'geschichte.repo-node-test
                  'geschichte.tree-test
                  'geschichte.workspace-node-test))
