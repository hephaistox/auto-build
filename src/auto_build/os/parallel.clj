(ns auto-build.os.parallel "Several things done at once, a bounded number of them.")

(defn processors-but-one
  "How many processes to run at once: one processor is left to the rest of the computer."
  []
  (max 1 (dec (.availableProcessors (Runtime/getRuntime)))))

(defn in-parallel
  "`f` on each of `coll`, `n` at once, in the order of `coll`. The first exception of `f` is thrown, once what was
  started is over; nothing more is started after it."
  [n f coll]
  (let [items (vec coll)
        todo (atom (seq (range (count items))))
        done (atom {})
        failure (atom nil)
        work (fn []
               (loop []
                 (let [[[i]] (swap-vals! todo next)]
                   (when (and i (nil? @failure))
                     (try (let [r (f (nth items i))] (swap! done assoc i r))
                          (catch Throwable e (compare-and-set! failure nil e)))
                     (recur)))))]
    (run! deref (doall (repeatedly (min n (count items)) #(future (work)))))
    (when-let [e @failure] (throw e))
    (mapv @done (range (count items)))))
