(ns auto-build.tasks.delivery-test
  (:require
   [auto-build.os.cmd         :as build-cmd]
   [auto-build.os.file        :as build-file]
   [auto-build.tasks.delivery :as sut]
   [clojure.test              :refer [deftest is]]))

(def printers
  {:subtitle (constantly nil)
   :normalln (constantly nil)
   :errorln (constantly nil)})

(deftest local-repo-test
  (let [dir (build-file/create-temp-dir "delivery")]
    (spit (str dir "app.jar") "jar")
    ;; A local identity, as CI runners have none; `git init` again in `local-repo` keeps it
    (build-cmd/muted ["git" "init" "-b" "master"] dir)
    (build-cmd/muted ["git" "config" "user.name" "test"] dir)
    (build-cmd/muted ["git" "config" "user.email" "test@example.invalid"] dir)
    (is (=
         :success
         (:status
          (sut/local-repo {:status :success} printers dir nil "https://example.invalid/repo.git"))))
    (is (= ["master"] (:out-stream (build-cmd/as-string ["git" "branch" "--show-current"] dir))))
    (is (= ["app.jar"] (:out-stream (build-cmd/as-string ["git" "ls-files"] dir)))
        "Every file is committed")
    (is (= ["clever"] (:out-stream (build-cmd/as-string ["git" "remote"] dir))))))
