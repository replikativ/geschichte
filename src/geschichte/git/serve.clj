(ns geschichte.git.serve
  "Protocol v2 as a server speaks it, after Git's `serve.c`. Transports read a
  request with `protocol-v2/read-request!` and send what `respond` returns."
  (:require [clojure.string :as str]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.upload-pack :as upload-pack]))

(def ^:private capabilities
  "In the order they are advertised. Those with a `:command` can be requested."
  [{:name "agent" :value "geschichte"}
   {:name "ls-refs" :value "unborn" :command ls-refs/command}
   {:name "fetch" :value "shallow wait-for-done filter" :command upload-pack/command}
   {:name "server-option"}
   {:name "object-format" :value "sha1"}])

(def ^:private capability (into {} (map (juxt :name identity)) capabilities))

(defn advertisement
  "The bytes with which a server opens protocol v2."
  ^bytes []
  (pkt/encode (concat ["version 2\n"]
                      (map (fn [{:keys [name value]}] (str name (when value (str "=" value)) "\n"))
                           capabilities)
                      [:flush])))

(defn- requested-command [keys]
  (reduce (fn [command line]
            (let [[name value] (str/split line #"=" 2)]
              (cond
                (= "command" name)
                (cond
                  command
                  (protocol/refuse! (str "command '" value "' requested after already requesting command '"
                                         (:name command) "'"))
                  (:command (capability value)) (capability value)
                  :else (protocol/refuse! (str "invalid command '" value "'")))

                (or (nil? (capability name)) (:command (capability name)))
                (protocol/refuse! (str "unknown capability '" line "'"))

                (and (= "object-format" name) (not= "sha1" value))
                (protocol/refuse! (str "mismatched object format: server sha1; client " value))

                :else command)))
          nil keys))

(defn respond
  "Answer a request read by `protocol-v2/read-request!`. Returns the `:frames`
  to send and, when a pack follows them, a function `:write!` that sends it to
  an OutputStream. Requests that cannot be answered get an `ERR` packet."
  [object-store {:keys [keys arguments]}]
  (try
    (if-let [{:keys [command]} (requested-command keys)]
      (command object-store arguments)
      (protocol/refuse! "no command requested"))
    (catch clojure.lang.ExceptionInfo error
      (if (= ::protocol/refused (:type (ex-data error)))
        {:frames [(str "ERR " (ex-message error))]}
        (throw error)))))
