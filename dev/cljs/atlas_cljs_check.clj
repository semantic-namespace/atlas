(ns atlas-cljs-check
  "Compiles atlas core's ClojureScript surface and fails on any warning
   (deprecations aside). The surface is what runs in the browser (atlas-js,
   atlas-ui): atlas.core, the registry, query, ontology, invariant and
   datalog namespaces, and every built-in ontology. atlas.ide and
   atlas.llm-ide are JVM tooling and stay out.

     clojure -M:cljs-check"
  (:require [cljs.analyzer :as ana]
            [cljs.build.api :as cljs]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def surface
  '[atlas.core atlas.registry atlas.registry.analysis
    atlas.query atlas.query.architecture
    atlas.ontology atlas.invariant atlas.invariant.datalog
    atlas.datalog atlas.datalog.explorer atlas.datalog.protocol atlas.datalog.impact])

(defn- ontologies []
  (for [f (sort (.listFiles (io/file "core/src/atlas/ontology")))
        :let [n (.getName f)]
        :when (str/ends-with? n ".cljc")]
    (symbol (str "atlas.ontology." (-> n (str/replace #"\.cljc$" "") (str/replace "_" "-"))))))

(defn -main [& _]
  (let [nss (concat surface (ontologies))
        dir (io/file "target/cljs-check")
        src (io/file dir "src/atlas_cljs_surface.cljs")
        warnings (atom [])]
    (io/make-parents src)
    (spit src (pr-str (list 'ns 'atlas-cljs-surface (cons :require (map vector nss)))))
    (cljs/build (str (.getParentFile src))
                {:output-dir (str (io/file dir "out"))
                 :optimizations :none
                 :warnings {:fn-deprecated false}
                 ;; warnings that are on, from atlas's own files (not datascript's)
                 :warning-handlers [(fn [type env extra]
                                      (when (and (get ana/*cljs-warnings* type)
                                                 (some-> ana/*cljs-file* str (str/includes? "atlas/")))
                                        (swap! warnings conj
                                               (ana/message env (ana/error-message type extra)))))]})
    (doseq [w (distinct @warnings)] (println "WARNING:" w))
    (println (count nss) "namespaces," (count (distinct @warnings)) "warnings")
    (shutdown-agents)
    (System/exit (if (empty? @warnings) 0 1))))
