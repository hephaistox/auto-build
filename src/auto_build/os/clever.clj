(ns auto-build.os.clever
  "The Clever CLI, the only place its command is written (socle:REQ-BIB-001).")

(defn app
  "The id of the Clever application whose address is `address`, the one Clever gives it; `nil` for another address."
  [address]
  (some->> (re-matches #"https://app-([0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12})\.cleverapps\.io"
                       address)
           second
           (str "app_")))

(defn stop-cmd
  "The command stopping the Clever application `id`."
  [id]
  ["clever" "stop" "--app" id])
