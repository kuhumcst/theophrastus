(ns dk.cst.theophrastus.impl.buffering
  "The Graph and the DatasetGraph of a buffered db: each reads from the one
  underneath it and keeps what is written to it in memory."
  (:require [dk.cst.theophrastus.impl.dataset :as dataset])
  (:import [java.util.function Predicate]
           [org.apache.jena.atlas.iterator Iter]
           [org.apache.jena.graph Graph GraphUtil Node Triple]
           [org.apache.jena.sparql.core DatasetGraph DatasetGraphMapLink
            GraphView Quad]
           [org.apache.jena.system.buffering BufferingGraph]
           [org.apache.jena.util.iterator WrappedIterator]))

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

(defn- deleted?
  "Whether the buffering Graph `g` has deleted the Triple `t`."
  [^BufferingGraph g t]
  (.contains (.getDeleted g) t))

(defn- added
  "The Graph of the triples that `g`, a named Graph of a buffering dataset,
  adds to the base. A buffering Graph keeps them apart. A Graph that was
  named after the dataset was made is in memory, so all of it is added."
  ^Graph [g]
  (if (instance? BufferingGraph g)
    (.getAdded ^BufferingGraph g)
    g))

(defn union-triples
  "The Triples that match `s`, `p` and `o` in the union of `graphs`, the
  named Graphs of a buffering dataset, each one once. `union` is the union
  graph of the dataset's base, which had `n` named graphs when the
  buffering dataset was made.

  They are the triples of `union` that one of the graphs still has, and the
  triples that the graphs add."
  ^Iter [^Graph union n graphs s p o]
  (let [buffers  (filterv #(instance? BufferingGraph %) graphs)
        ;; `union` still has the triples of a graph that was removed
        removed? (< (count buffers) n)
        deleting (filterv #(not (.isEmpty (.getDeleted ^BufferingGraph %)))
                          buffers)
        in-some? (fn [t]
                   (some #(and (not (deleted? % t))
                               (.contains ^Graph (.get ^BufferingGraph %)
                                          ^Triple t))
                         buffers))
        kept?    (fn [t]
                   (or (and (not removed?)
                            (not-any? #(deleted? % t) deleting))
                       (in-some? t)))
        extra    (into []
                       (comp (map added)
                             (remove #(.isEmpty ^Graph %))
                             (mapcat #(iterator-seq (.find ^Graph % s p o)))
                             (remove #(and (.contains union ^Triple %)
                                           (kept? %)))
                             (distinct))
                       graphs)]
    (-> (Iter/iter (.find union s p o))
        (.filter (reify Predicate
                   (test [_ t] (boolean (kept? t)))))
        (.append (.iterator ^Iterable extra)))))

;; Jena's view of a union searches each named graph of its dataset. A store
;; such as TDB2 has an index of its union, so one search there and a look in
;; the buffers is much faster.
(defn- union-view
  "The union of the named graphs of the buffering DatasetGraph `dsg`, as a
  view of it. It finds its triples in `union` and in the buffers (see
  union-triples for `union` and `n`)."
  ^GraphView [^DatasetGraph dsg ^Graph union n]
  (let [triples (fn [s p o]
                  (union-triples union n
                                 (mapv #(.getGraph dsg %)
                                       (iterator-seq (.listGraphNodes dsg)))
                                 s p o))]
    ;; GraphView answers a find and a stream in separate methods
    (proxy [GraphView] [dsg Quad/unionGraph]
      (graphUnionFind [s p o]
        (WrappedIterator/createNoRemove (triples s p o)))
      (stream
        ([] (Iter/asStream (triples Node/ANY Node/ANY Node/ANY)))
        ([s p o] (Iter/asStream (triples s p o)))))))

(defn dataset-graph
  "A DatasetGraph that reads from the DatasetGraph `base` and keeps every
  write to it in memory. Its default graph and each of its named graphs is a
  buffering Graph (see graph) of the one in `base`.

  It links the named graphs that `base` has when it's made, so make it in a
  transaction on `base`. Its union graph reads the union graph of `base`
  (see union-view), so it also has the triples of a graph that `base` gets
  later."
  ^DatasetGraph [^DatasetGraph base]
  (let [union (dataset/union-graph base)
        nodes (vec (iterator-seq (.listGraphNodes base)))
        dsg   (proxy [DatasetGraphMapLink] [(graph (.getDefaultGraph base))]
                (getUnionGraph []
                  (union-view this union (count nodes))))]
    (doseq [^Node n nodes]
      (.addGraph dsg n (graph (.getGraph base n))))
    dsg))
