(ns dk.cst.theophrastus.impl.buffering
  "The Graph and the DatasetGraph of a buffered db: each reads from the one
  underneath it and keeps what is written to it in memory."
  (:import [org.apache.jena.graph Graph GraphUtil Node]
           [org.apache.jena.sparql.core DatasetGraph DatasetGraphFactory]
           [org.apache.jena.system.buffering BufferingGraph]))

;; Jena's BufferingGraph only buffers add and delete. Its remove and clear
;; are those of GraphWrapper, which change the graph underneath.
(defn graph
  "A Graph that reads from the Graph `base` and keeps every write to it in
  memory."
  ^BufferingGraph [^Graph base]
  (proxy [BufferingGraph] [base]
    (remove [^Node s ^Node p ^Node o]
      (let [^Graph g this]
        (GraphUtil/remove g s p o)))
    (clear []
      (let [^Graph g this]
        (GraphUtil/remove g Node/ANY Node/ANY Node/ANY)))))

(defn dataset-graph
  "A DatasetGraph that reads from the DatasetGraph `base` and keeps every
  write to it in memory. Its default graph and each of its named graphs is a
  buffering Graph (see graph) of the one in `base`.

  It links the named graphs that `base` has when it's made, so make it in a
  transaction on `base`."
  ^DatasetGraph [^DatasetGraph base]
  (let [dsg (DatasetGraphFactory/createGeneral (graph (.getDefaultGraph base)))]
    (doseq [^Node n (iterator-seq (.listGraphNodes base))]
      (.addGraph dsg n (graph (.getGraph base n))))
    dsg))
