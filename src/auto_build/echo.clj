(ns auto-build.echo
  (:require
   [auto-build.echo.headers :as build-echo-headers]))

(def level1-header
  (let [{:keys [h1 h1-valid h1-error h2 h2-error h3 normalln errorln uri-str exceptionln print-cmd]}
        build-echo-headers/printers]
    {:title h1
     :title-valid h1-valid
     :title-error h1-error
     :subtitle h2
     :subtitle-error h2-error
     :subsubtitle h3
     :normalln normalln
     :errorln errorln
     :print-cmd print-cmd
     :exceptionln exceptionln
     :uri-str uri-str}))
