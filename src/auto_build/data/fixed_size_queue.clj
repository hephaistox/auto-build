(ns auto-build.data.fixed-size-queue
  "Fixed length queue: once full, enqueuing a value drops the oldest one."
  (:refer-clojure :exclude [pop enqueue peek]))

(defn init
  "An empty queue keeping at most `size` values."
  [size]
  {:iqueue clojure.lang.PersistentQueue/EMPTY
   :size size})

(defn pop "Drops the oldest value of `queue`." [queue] (update queue :iqueue clojure.core/pop))

(defn enqueue
  "Adds `x` to `queue`, dropping its oldest value when it is full."
  [queue x]
  (let [{:keys [size iqueue]} queue]
    (if (pos? size)
      (cond-> (update queue :iqueue conj x)
        (>= (count iqueue) size) pop)
      queue)))

(defn peek "The oldest value of `queue`." [queue] (clojure.core/peek (:iqueue queue)))

(defn content "The values of `queue`, from the oldest to the newest." [queue] (vec (:iqueue queue)))
