(ns dk.cst.theophrastus.impl.buffering
  "The Graph and the DatasetGraph of a buffered db: each reads from the one
  underneath it and keeps what is written to it in memory."
  (:require [dk.cst.theophrastus.impl.dataset :as dataset])
  (:import [java.util ArrayList LinkedHashSet List Set]
           [java.util.function Predicate]
           [org.apache.jena.atlas.iterator Iter]
           [org.apache.jena.graph Graph GraphUtil Node Triple]
           [org.apache.jena.sparql.core DatasetGraph DatasetGraphMapLink
            GraphView Quad]
           [org.apache.jena.system.buffering BufferingGraph]
           [org.apache.jena.util.iterator ExtendedIterator WrappedIterator]))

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

(defn- deletions
  "The Set of the Triples that `g`, a named Graph of a buffering dataset,
  has deleted from the base, or nil when it has deleted none."
  [g]
  (when (instance? BufferingGraph g)
    (let [deleted (.getDeleted ^BufferingGraph g)]
      (when-not (.isEmpty deleted)
        deleted))))

(defn- additions
  "The Graph of the Triples that `g`, a named Graph of a buffering dataset,
  adds to the base, or nil when it adds none. A Graph that doesn't buffer
  was named after the dataset was made and is in memory, so all of it is
  added."
  [g]
  (if (instance? BufferingGraph g)
    (let [added (.getAdded ^BufferingGraph g)]
      ;; size is a count in a memory graph, while isEmpty is a search
      (when (pos? (.size added))
        added))
    g))

;; Written as a Java loop: a reasoner searches the union graph hundreds of
;; times for one answer, and making sequences here took longer than a search.
(defn- changes
  "What the named graphs of the buffering DatasetGraph `dsg` hold in memory,
  as three Lists: the buffering Graphs, the deletions of each graph and the
  additions of each graph."
  [^DatasetGraph dsg]
  (let [buffers (ArrayList.)
        deleted (ArrayList.)
        added   (ArrayList.)
        nodes   (.listGraphNodes dsg)]
    (while (.hasNext nodes)
      (let [g (.getGraph dsg (.next nodes))]
        (when (instance? BufferingGraph g)
          (.add buffers g))
        (when-some [d (deletions g)]
          (.add deleted d))
        (when-some [a (additions g)]
          (.add added a))))
    [buffers deleted added]))

;; A loop instead of `some`, which would make a sequence for every triple
;; that a search finds.
(defn- in-any?
  "Whether one of `sets`, a List of Sets, contains `x`."
  [^List sets x]
  (loop [i 0]
    (and (< i (.size sets))
         (or (.contains ^Set (.get sets i) x)
             (recur (inc i))))))

;; A Java loop for the same reason as changes. The set is only made when a
;; search matches something, which few do.
(defn- matches
  "The Triples that match `s`, `p` and `o` in one of `graphs`, a List of
  Graphs, as a Set in the order found, or nil when there are none."
  [^List graphs s p o]
  (loop [i 0, found nil]
    (if (< i (.size graphs))
      (let [triples (.find ^Graph (.get graphs i) s p o)]
        (recur (inc i)
               (if (.hasNext triples)
                 (doto ^Set (or found (LinkedHashSet.))
                   (.addAll (.toList triples)))
                 found)))
      found)))

(defn- filter-keep
  "The items of the ExtendedIterator `iter` that `pred` is true for: Jena's
  filterKeep with a Clojure function."
  ^ExtendedIterator [^ExtendedIterator iter pred]
  (.filterKeep iter (reify Predicate
                      (test [_ x] (boolean (pred x))))))

(defn- and-then
  "The items of the ExtendedIterator `iter`, then those of `coll`, which may
  be empty or nil: Jena's andThen with a Clojure collection."
  ^ExtendedIterator [^ExtendedIterator iter coll]
  (if-let [items (seq coll)]
    (.andThen iter (.iterator ^Iterable items))
    iter))

(defn- held?
  "Whether the base of one of `buffers` has the Triple `t` and the buffer
  hasn't deleted it."
  [buffers ^Triple t]
  (some (fn [^BufferingGraph g]
          (and (not (.contains (.getDeleted g) t))
               (.contains (.get g) t)))
        buffers))

(defn union-triples
  "The Triples that match `s`, `p` and `o` in the union of the named graphs
  of the buffering DatasetGraph `dsg`, each one once. `union` is the union
  graph of the base of `dsg`, which had `n` named graphs when `dsg` was made.

  They are the triples of `union` that one of the graphs still has, and the
  triples that the graphs add."
  ^ExtendedIterator [^DatasetGraph dsg ^Graph union n s p o]
  (let [[buffers deleted added] (changes dsg)
        ;; `union` still has the triples of a graph that was removed
        removed? (< (count buffers) n)
        kept?    (fn [t]
                   (or (not (or removed? (in-any? deleted t)))
                       (held? buffers t)))
        shown?   (fn [t]
                   (and (.contains union t) (kept? t)))]
    (-> (.find union s p o)
        (filter-keep kept?)
        (and-then (remove shown? (matches added s p o))))))

;; Jena's view of a union searches each named graph of its dataset. A store
;; such as TDB2 has an index of its union, so one search there and a look in
;; the buffers is much faster.
(defn- union-view
  "The union of the named graphs of the buffering DatasetGraph `dsg`, as a
  view of it. It finds its triples in `union` and in the buffers (see
  union-triples for `union` and `n`)."
  ^GraphView [^DatasetGraph dsg ^Graph union n]
  ;; GraphView answers a find and a stream in separate methods
  (proxy [GraphView] [dsg Quad/unionGraph]
    (graphUnionFind [s p o]
      (WrappedIterator/createNoRemove (union-triples dsg union n s p o)))
    (stream
      ([]
       (Iter/asStream (union-triples dsg union n Node/ANY Node/ANY Node/ANY)))
      ([s p o]
       (Iter/asStream (union-triples dsg union n s p o))))))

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
