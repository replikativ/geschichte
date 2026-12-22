(ns geschichte.git.cache
  "Explicit, bounded caches for Git pack access.

  A CacheService is a resource owned by one repository/tenant unless callers
  deliberately share it. Cached values never retain Datahike connections."
  (:import [java.io Closeable]))

(def default-limits
  {:chunk-bytes (* 64 1024 1024)
   :resolved-bytes (* 96 1024 1024)
   :packs 8})

(defrecord CacheService [limits chunks packs closed?]
  Closeable
  (close [_]
    (reset! closed? true)
    (reset! chunks {:tick 0 :used {} :entries {} :weight 0})
    (reset! packs {:tick 0 :used {} :entries {}})))

(defn create
  "Create an independent cache service. Limits are byte/count budgets and may
  override `default-limits`."
  ([] (create nil))
  ([limits]
   (let [limits (merge default-limits limits)]
     (doseq [[name value] limits]
       (when-not (and (integer? value) (pos? value))
         (throw (ex-info "Git cache limits must be positive integers"
                         {:limit name :value value}))))
     (->CacheService limits
                     (atom {:tick 0 :used {} :entries {} :weight 0})
                     (atom {:tick 0 :used {} :entries {}})
                     (atom false)))))

(defn close! [service]
  (.close ^Closeable service))

(defn closed? [service]
  @(:closed? service))

(defn- ensure-open! [service]
  (when (closed? service)
    (throw (ex-info "Git cache service is closed" {}))))

(defn- touch
  "Mark `key` as most recently used. Hits are far more common than evictions,
  so a hit costs one map update and only an eviction searches for the oldest."
  [{:keys [tick] :as state} key]
  (-> state
      (assoc :tick (inc (long tick)))
      (update :used assoc key tick)))

(defn- touch-present
  "`touch`, unless another reader has evicted `key` meanwhile."
  [state key]
  (if (contains? (:entries state) key) (touch state key) state))

(defn- oldest [{:keys [used]}]
  (key (apply min-key val used)))

(defn- evict [state key]
  (-> state (update :entries dissoc key) (update :used dissoc key)))

(defn chunk!
  "Return a cached immutable byte array or load and cache it. `key` must include
  tenant/store identity. The cache is weighted by byte length."
  [service key load-fn]
  (ensure-open! service)
  (if-let [value (get-in @(:chunks service) [:entries key])]
    (do (swap! (:chunks service) touch-present key) value)
    (let [^bytes candidate (load-fn)
          size (alength candidate)
          limit (long (get-in service [:limits :chunk-bytes]))]
      (if (> size limit)
        candidate
        (let [state
              (swap! (:chunks service)
                     (fn [state]
                       (if (contains? (:entries state) key)
                         (touch state key)
                         (loop [state (-> (touch state key)
                                          (assoc-in [:entries key] candidate)
                                          (update :weight + size))]
                           (if (and (> (long (:weight state)) limit)
                                    (> (count (:entries state)) 1))
                             (let [evicted (oldest state)
                                   ^bytes value (get-in state [:entries evicted])]
                               (recur (update (evict state evicted)
                                              :weight - (alength value))))
                             state)))))]
          (get-in state [:entries key]))))))

(defn pack!
  "Return or create a cached immutable pack index plus its bounded resolution
  cache. Pack entries must not contain connections or other closeable handles."
  [service key create-fn]
  (ensure-open! service)
  (if-let [entry (get-in @(:packs service) [:entries key])]
    (do (swap! (:packs service) touch-present key) entry)
    (let [candidate (create-fn)
          limit (long (get-in service [:limits :packs]))
          state
          (swap! (:packs service)
                 (fn [state]
                   (if (contains? (:entries state) key)
                     (touch state key)
                     (loop [state (assoc-in (touch state key) [:entries key] candidate)]
                       (if (> (count (:entries state)) limit)
                         (recur (evict state (oldest state)))
                         state)))))]
      (get-in state [:entries key]))))

(defn resolution-limit
  "Per-pack share of the service-wide reconstructed-object budget."
  [service]
  (quot (long (get-in service [:limits :resolved-bytes]))
        (max 1 (long (get-in service [:limits :packs])))))

(defn stats [service]
  {:closed? (closed? service)
   :chunk-bytes (:weight @(:chunks service))
   :chunks (count (:entries @(:chunks service)))
   :packs (count (:entries @(:packs service)))
   :limits (:limits service)})
