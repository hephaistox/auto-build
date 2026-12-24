(ns auto-build.tasks.resources
  "Fails when a media file a project delivers, an image, a font, an icon or a sound, is not in its list of resources, the one
  giving their provenance and their licence: a list kept by hand falls behind without anyone seeing it. The list is
  checked for the names, not for what it says of them."
  (:require
   [auto-build.os.exit-codes    :as build-exit-codes]
   [auto-build.tasks.repo-state :as repo-state]
   [babashka.fs                 :as fs]
   [clojure.string              :as str]))

(def media-re
  "The files that are resources, by their extension."
  #"(?i)\.(avif|bmp|eot|flac|gif|ico|jpe?g|m4a|mp3|mp4|oga|ogg|ogv|otf|pdf|png|svg|tiff?|ttf|wav|webm|webp|woff2?)$")

(defn listed?
  "Is the path `file` written in `text`, alone and not as the end of another path?"
  [text file]
  (boolean (re-find (re-pattern (str "(?<![\\w./-])(?:\\./)?"
                                     (java.util.regex.Pattern/quote file)
                                     "(?![\\w-]|\\.\\w)"))
                    text)))

(defn missing
  "The media files among `files`, under one of `dirs` when there are some, that `text` does not list."
  [files dirs text]
  (->> files
       (filter #(re-find media-re %))
       (filter (fn [f] (or (empty? dirs) (some #(fs/starts-with? f %) dirs))))
       (remove #(listed? text %))
       sort))

(defn resources
  "Checks that each media file `app-dir` tracks in git, in its directories `:dirs`, all by default, is in one of the files
  `:lists`, `README.org` by default, by its path in the repository. Returns an exit code."
  ([printers app-dir] (resources printers app-dir {}))
  ([{:keys [title normalln errorln uri-str]}
    app-dir
    {:keys [dirs lists]
     :or {lists ["README.org"]}}]
   (title "Resources listed with their licence")
   (let [files (repo-state/out-lines app-dir "git" "-c" "core.quotePath=false" "ls-files")
         absent (remove #(fs/exists? (fs/path app-dir %)) lists)
         text (str/join "\n"
                        (map #(slurp (str (fs/path app-dir %)))
                             (filter #(fs/exists? (fs/path app-dir %)) lists)))
         not-listed (missing files dirs text)]
     (doseq [l absent] (errorln "The list of resources" (uri-str l) "does not exist"))
     (doseq [f not-listed]
       (errorln (uri-str f) "is not listed in" (str/join ", " (map uri-str lists))))
     (when (nil? files) (errorln "The files of the repository can't be read with git"))
     (if (or (nil? files) (seq absent) (seq not-listed))
       build-exit-codes/general-errors
       (do (normalln "Every resource is listed") build-exit-codes/ok)))))
