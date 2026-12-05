(ns auto-build.code.formatter
  "Format code to apply rules in `zprintrc`.

  Proxy to [zprint](https://github.com/kkinnear/zprint)"
  (:refer-clojure :exclude [format])
  (:require
   [auto-build.os.cmd                   :as build-cmd]
   [auto-build.os.edn-utils.impl.reader :as build-impl-edn-reader]
   [auto-build.os.file                  :as build-file]))

(defn formatter-setup
  "Returns a map describing if zprint is set up: its configuration file, `~/.zprintrc` by default, must contain
  `:search-config? true` for zprint to read the project `.zprintrc`."
  ([printers] (formatter-setup printers (build-file/expand-home-str "~/.zprintrc")))
  ([{:keys [errorln normalln uri-str]
     :as _printers}
    zprint-cfg-filepath]
   (let [home-setup-filedesc (->> zprint-cfg-filepath
                                  (build-impl-edn-reader/read-edn nil))
         {:keys [edn status]} home-setup-filedesc]
     (if-not (= status :success)
       (do (when normalln
             (normalln "zprint configuration is missing:"
                       ((if (fn? uri-str) uri-str identity) zprint-cfg-filepath)))
           {:status :fail
            :zprintrc home-setup-filedesc})
       (if (get edn :search-config?)
         {:status :success
          :zprintrc home-setup-filedesc}
         (do
           (when errorln
             (errorln
              "zprint local configuration is wrong. Please add `:search-config? true` in your `~/.zprintc`"))
           {:status :fail
            :zprintrc home-setup-filedesc}))))))

(defn format-file-cmd
  "Command to format the `filepath` with zprint."
  [filepath]
  (when filepath ["zprint" "-w" (if (string? filepath) filepath (.getFile filepath))]))

(defn format-file
  "Formats `filepath` with zprint, when zprint is set up. Returns the process map, with the setup in `:config-file`."
  [{:keys [normalln errorln uri-str]
    :as printers}
   app-dir
   filepath]
  (let [{:keys [status]
         :as formatter}
        (formatter-setup printers)]
    (if (= status :fail)
      ;; formatter-setup has already printed why
      (do (errorln "Can't format file" (uri-str filepath) "as formatter is not setup properly")
          {:status :formatter-not-setup
           :config-file formatter})
      (-> filepath
          format-file-cmd
          (build-cmd/print-on-error app-dir normalln errorln 10 100 100)
          (assoc :config-file formatter)))))
