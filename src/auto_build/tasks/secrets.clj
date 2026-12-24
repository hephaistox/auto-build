(ns auto-build.tasks.secrets
  "Looks for a secret in the commits about to be pushed: once on GitHub it stays in the history, and must be revoked. The
  push protection of GitHub does the same, but not for a private repository of its free offer (socle:REQ-SEC-012).

  Only what has a known form is recognized: private keys, the tokens of the services the projects use, a password
  written in an address. A plain password has none, and is not seen. A line that looks like a secret and is none carries
  the words `not-a-secret`."
  (:require
   [clojure.string :as str]))

(def kinds
  "What is recognized as a secret: its name, and its form."
  [["private key" #"-----BEGIN (?:[A-Z]+ )*PRIVATE KEY(?: BLOCK)?-----"]
   ["GitHub token" #"\b(?:gh[pousr]_[A-Za-z0-9]{36}|github_pat_[A-Za-z0-9_]{60})"]
   ["GitLab token" #"\bglpat-[A-Za-z0-9_-]{20}"]
   ["Clojars token" #"\bCLOJARS_[0-9a-f]{60}"]
   ["npm token" #"\bnpm_[A-Za-z0-9]{36}"]
   ["AWS key" #"\b(?:AKIA|ASIA)[0-9A-Z]{16}\b"]
   ["Google key" #"\bAIza[A-Za-z0-9_-]{35}"]
   ["Slack token" #"\bxox[abeoprs]-[A-Za-z0-9-]{20}"]
   ["Stripe key" #"\b[rs]k_live_[A-Za-z0-9]{20}"]
   ["key of an AI service" #"\bsk-(?:ant|proj)-[A-Za-z0-9_-]{20}"]
   ["Brevo key" #"\bxkeysib-[0-9a-f]{60}"]
   ["SendGrid key" #"\bSG\.[A-Za-z0-9_-]{22}\.[A-Za-z0-9_-]{43}"]
   ["Telegram token" #"\b[0-9]{8,10}:AA[A-Za-z0-9_-]{33}"]
   ;; a variable (`$PASSWORD`, `{password}`) is no password, a local or example server has none to protect
   ["password in an address"
    #"\b[a-z][a-z0-9+.-]*://[^/\s:@\"'$<{%]+:[^/\s:@\"'$<{%]{6,}@(?!localhost|127\.|[^/\s\"']*example)"]])

(def not-a-secret "The words a line carries when it only looks like a secret." "not-a-secret")

(defn kinds-in
  "The names of the [[kinds]] of secret the `line` has."
  [line]
  (when-not (str/includes? line not-a-secret) (for [[kind re] kinds :when (re-find re line)] kind)))

(defn in-diff
  "The secrets the lines added by `diff`, the output of `git log -p`, hold: `{:file :kind}` each, never the secret itself."
  [diff]
  (loop [[line & more :as lines] (str/split-lines (str diff))
         ;; the header of a file, before its first `@@`: its `+++` is no line added
         header? true
         file nil
         found []]
    (cond
      (empty? lines) (distinct found)
      (str/starts-with? line "diff --git ") (recur more true nil found)
      (and header? (str/starts-with? line "+++ "))
      (recur more header? (str/replace (subs line 4) #"^\"?b/|\"$" "") found)
      (str/starts-with? line "@@") (recur more false file found)
      (and (not header?) (str/starts-with? line "+")) (recur more
                                                             header?
                                                             file
                                                             (into found
                                                                   (map (fn [kind]
                                                                          {:file file
                                                                           :kind kind}))
                                                                   (kinds-in (subs line 1))))
      :else (recur more header? file found))))
