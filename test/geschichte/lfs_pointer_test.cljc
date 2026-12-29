(ns geschichte.lfs-pointer-test
  (:require [clojure.string :as str]
            #?(:clj [clojure.test :refer [deftest is]] :cljs [cljs.test :refer-macros [deftest is]])
            [geschichte.bytes :as bytes]
            [geschichte.lfs :as lfs]))

(deftest pointers
  (let [file {:oid (apply str (repeat 64 "a")) :size 12345} text (lfs/pointer file)]
    (is (= (str "version https://git-lfs.github.com/spec/v1\noid sha256:" (:oid file) "\nsize 12345\n") text))
    (is (= file (lfs/parse-pointer text) (lfs/read-pointer (bytes/utf8 text))
           (lfs/parse-pointer (str/replace text "\n" "\r\n"))
           (lfs/parse-pointer (str/replace text "git-lfs" "hawser"))))
    (is (= file (lfs/parse-pointer (str/replace text "oid" "ext-0-foo sha256:abc\noid"))))
    (doseq [other ["" "version 1\n" (str/replace text "aaaa" "xyz") (str/replace text "12345" "-1")
                   (str text (apply str (repeat 1024 " ")))]]
      (is (nil? (lfs/parse-pointer other))))
    (is (nil? (lfs/read-pointer #?(:clj (byte-array [-1 -2]) :cljs (js/Uint8Array. #js [255 254])))))
    (is (= "*.mp4 filter=lfs diff=lfs merge=lfs -text\n" (lfs/attributes "*.mp4")))
    (is (= "Calls/Team[[:space:]]room/* filter=lfs diff=lfs merge=lfs -text\n" (lfs/attributes "Calls/Team room/*")))))
