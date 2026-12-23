(ns geschichte.code.tree-sitter
  "The syntax of programming languages, by tree-sitter (https://tree-sitter.github.io).

  Optional. Requires `run.endive/runtime` and `run.endive/compiler` (the
  `:tree-sitter` alias), which run the WebAssembly build of tree-sitter in
  resources as JVM bytecode: there is nothing native to install or to load. See
  build/tree-sitter/build.sh for how that is built."
  (:require [clojure.java.io :as io])
  (:import [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.util List]
           [java.util.concurrent ConcurrentLinkedQueue]
           [java.util.function Function]
           [run.endive.compiler MachineFactoryCompiler]
           [run.endive.runtime ByteArrayMemory ExportFunction HostFunction ImportFunction ImportValues Instance
            Memory WasmFunctionHandle]
           [run.endive.wasm Parser WasmModule]
           [run.endive.wasm.types FunctionType ValType]))

(def ^:private languages {:python 0})

(def ^:private program
  "The module and what makes machines of it: compiled once, in half a second."
  (delay
    (with-open [in (io/input-stream (or (io/resource "geschichte/tree-sitter/parsers.wasm")
                                        (throw (ex-info "The parsers are missing" {:type ::missing}))))]
      (let [module (Parser/parse in)]
        [module (MachineFactoryCompiler/compile ^WasmModule module)]))))

(defn- unavailable
  "What the C library imports to write to files, which the parser never does."
  [name parameters]
  (let [^List parameters parameters
        ^List results [ValType/I32]]
    (HostFunction. "wasi_snapshot_preview1" name (FunctionType/of parameters results)
                   (reify WasmFunctionHandle (apply [_ _ _] (long-array [8]))))))

(defn- call [^Instance instance name & arguments]
  (let [^ExportFunction function (.export instance name)
        result (.apply function (long-array arguments))]
    (when (and result (pos? (alength result))) (int (aget result 0)))))

(defn- start
  "A parser: an instance with memory of its own, for one thread at a time."
  []
  (let [[module machine] @program
        [I J] [ValType/I32 ValType/I64]
        imports (-> (ImportValues/builder)
                    (.addFunction (into-array ImportFunction [(unavailable "fd_close" [I])
                                                              (unavailable "fd_seek" [I J I I])
                                                              (unavailable "fd_write" [I I I I])]))
                    .build)
        instance (-> (Instance/builder ^WasmModule module)
                     (.withImportValues imports)
                     (.withMachineFactory machine)
                     (.withMemoryFactory (reify Function (apply [_ limits] (ByteArrayMemory. limits))))
                     .build)]
    (call instance "_initialize")
    instance))

(def ^:private idle (ConcurrentLinkedQueue.))

(defn- names
  "The names of the symbols and fields of a language, by their numbers."
  [^Instance instance language]
  (let [memory (.memory instance)
        listed (fn [count name]
                 (vec (for [i (range (call instance count language))]
                        (let [at (call instance name language i)]
                          (when-not (zero? (int at)) (.readCString memory (int at)))))))]
    {:symbols (listed "symbol_count" "symbol_name")
     ;; Fields start at 1 and the count leaves that out.
     :fields (conj (listed "field_count" "field_name")
                   (.readCString memory (int (call instance "field_name" language (call instance "field_count" language)))))}))

(def ^:private known-names (atom {}))

(defn- nodes
  "The numbers that the parser returns for a text: five of each node after two."
  ^ints [^Instance instance language ^String text]
  (let [payload (.getBytes text StandardCharsets/UTF_16LE)
        in (call instance "allocate" (max 1 (alength payload)))
        _ (when (zero? (int in)) (throw (ex-info "Too large to parse" {:type ::memory})))
        ^Memory memory (.memory instance)
        _ (.write memory (int in) payload)
        out (int (call instance "parse" language in (alength payload)))
        _ (when (zero? out) (throw (ex-info "Too large to parse" {:type ::memory})))
        numbers (int-array (+ 2 (* 5 (.readInt memory out))))]
    (-> (ByteBuffer/wrap (.readBytes memory out (* 4 (alength numbers))))
        (.order ByteOrder/LITTLE_ENDIAN)
        .asIntBuffer
        (.get numbers))
    (call instance "release" in)
    (call instance "release" out)
    numbers))

(defn- tree
  "Nested nodes of the numbers."
  [{:keys [symbols fields]} ^ints numbers]
  (let [end (alength numbers)
        ;; The nodes in the order of the text: each goes with those right after
        ;; it that are deeper. Read backwards, these are done before it.
        open (java.util.ArrayDeque.)]
    (loop [at (- end 5)]
      (if (< at 2)
        (first open)
        (let [depth (aget numbers (+ at 4))
              children (loop [children (transient [])]
                         (let [node (.peek open)]
                           (if (and node (> (long (:depth node)) depth))
                             (recur (conj! children (dissoc (.pop open) :depth)))
                             (persistent! children))))
              field (aget numbers (+ at 1))]
          (.push open (cond-> {:type (nth symbols (aget numbers at) "ERROR")
                               :from (quot (aget numbers (+ at 2)) 2)
                               :to (quot (aget numbers (+ at 3)) 2)
                               :depth depth
                               :children children}
                        (pos? field) (assoc :field (nth fields field))))
          (recur (- at 5)))))))

(defn parse
  "The syntax of `text` in `language` (:python): the root of nested maps with

    :type      what it is, as the grammar calls it: \"function_definition\"
    :field     what it is to the node it is in, if that has a name: \"body\"
    :from :to  where it is in `text`
    :children  the nodes in it, without keywords and punctuation

  Where the syntax is wrong it goes on after an \"ERROR\" node, and the root has
  `:error? true`. For any number of threads at once."
  [language ^String text]
  (let [number (or (languages language) (throw (ex-info (str "No parser for " language) {:type ::language})))
        instance (or (.poll ^ConcurrentLinkedQueue idle) (start))
        named (or (@known-names language)
                  (get (swap! known-names assoc language (names instance number)) language))
        numbers (nodes instance number text)]
    ;; After an exception its memory is in an unknown state, and it is let go.
    (.offer ^ConcurrentLinkedQueue idle instance)
    (-> (tree named numbers)
        (dissoc :depth)
        (assoc :error? (not (zero? (aget numbers 1)))))))
