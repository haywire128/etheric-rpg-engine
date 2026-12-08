(ns test-runner
  "Zero-dependency Clojure test runner discovering all *_test.clj files under test/."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t]))

(defn- file->ns-sym
  [^java.io.File root ^java.io.File f]
  (let [rel (.relativize (.toPath root) (.toPath f))]
    (-> (str rel)
        (str/replace #"\.clj$" "")
        (str/replace "/" ".")
        (str/replace "\\" ".")
        (str/replace "_" "-")
        symbol)))

(defn- discover-test-namespaces
  []
  (let [root (io/file "test")]
    (if-not (.exists root)
      []
      (->> (file-seq root)
           (filter #(and (.isFile ^java.io.File %)
                         (str/ends-with? (.getName ^java.io.File %) "_test.clj")))
           (map #(file->ns-sym root %))
           sort
           vec))))

(defn -main
  [& _args]
  (let [ns-syms (discover-test-namespaces)]
    (if (empty? ns-syms)
      (do
        (println "test-runner: 0 test namespaces discovered (clean v2 scaffold).")
        (System/exit 0))
      (do
        (doseq [ns-sym ns-syms]
          (require ns-sym))
        (let [{:keys [fail error]} (apply t/run-tests ns-syms)]
          (System/exit (if (zero? (+ (or fail 0) (or error 0))) 0 1)))))))
