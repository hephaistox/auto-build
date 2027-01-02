(ns auto-build.os.curl
  "curl, the only place its command is written (socle:REQ-BIB-001)."
  (:require
   [babashka.process :as p]))

(defn answer-cmd
  "The command asking `url`, 20 s at most, whose output [[answer]] reads."
  [url]
  ["curl" "-s" "-m" "20" "-w" "\n%{http_code}" url])

(defn answer
  "`{:code :body}` read in the `out` of [[answer-cmd]], the code \"000\" when nothing answered."
  [out]
  (let [[_ body code] (re-matches #"(?s)(.*)\n(\d{3})" out)]
    {:code (or code "000")
     :body body}))

(defn document
  "The text at `url`, `nil` when it can't be read."
  [url]
  (let [{:keys [exit out]} (p/shell {:continue true
                                     :out :string
                                     :err :string}
                                    "curl"
                                    "-fsSL" "--retry"
                                    "3" "--max-time"
                                    "30" url)]
    (when (zero? exit) out)))
