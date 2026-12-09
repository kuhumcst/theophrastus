(ns dk.cst.theophrastus.buffered-test
  "A buffered db of each kind of db: what it reads, where its writes go and
  which transactions it uses."
  (:require [clojure.test :refer [deftest is testing]]
            [dk.cst.theophrastus :as theo]
            [dk.cst.theophrastus.rules :as rules]
            [dk.cst.theophrastus.term :as term]
            [dk.cst.theophrastus.txn :as txn])
  (:import [org.apache.jena.graph Node]
           [org.apache.jena.tdb2 TDB2Factory]))

(def prefixes
  "The default prefixes and one for the examples."
  (assoc term/default-prefixes :ex "<http://example.com/>"))

(def data
  "Two labels."
  [[:ex/a :rdfs/label "one"]
   [:ex/b :rdfs/label "two"]])

(defn labels
  "The labels in `db`, as a set."
  [db]
  (set (map last (theo/triples db ['_ :rdfs/label '_]))))

(defn stores
  "A new db of each kind of Dataset, by what it is."
  []
  {"an in-memory Dataset" (theo/db {:prefixes prefixes})
   "a TDB2 Dataset"       (theo/db (TDB2Factory/createDataset)
                                   {:prefixes prefixes})})

(defn graphs
  "A new db of each kind of graph, by what it is."
  []
  (into {"a plain Model" (theo/db {:prefixes prefixes :transactional? false})}
        (for [[kind store] (stores)
              [what f] {"the default graph of " theo/default-graph
                        "a named graph of "     #(theo/named-graph % :ex/g)}]
          [(str what kind) (f store)])))

(deftest buffered-graph
  (doseq [[kind base] (graphs)]
    (testing kind
      (theo/transact! base data)
      (let [b (theo/buffered base)]
        (is (= #{"one" "two"} (labels b))
            "it reads what the db has")
        (theo/transact! b [[:ex/c :rdfs/label "three"]])
        (theo/retract! b [:ex/a :rdfs/label '_])
        (is (= #{"two" "three"} (labels b))
            "and what is written to it")
        (theo/update! b "DELETE WHERE { ex:b ?p ?o }")
        (theo/update! b "INSERT DATA { ex:d rdfs:label 'four' }")
        (is (= #{"three" "four"} (labels b))
            "also by a SPARQL Update")
        (is (= #{"one" "two"} (labels base))
            "the db itself doesn't change")
        ;; Jena's own BufferingGraph would empty the db here
        (theo/update! b "CLEAR DEFAULT")
        (is (empty? (labels b)))
        (txn/with-write-transaction b
          (.remove (theo/jena-graph b) Node/ANY Node/ANY Node/ANY))
        (is (= #{"one" "two"} (labels base))
            "nor when the buffered db is emptied")))))

(deftest buffered-dataset
  (doseq [[kind base] (stores)]
    (testing kind
      (theo/transact! base data)
      (theo/transact! (theo/named-graph base :ex/g)
                      [[:ex/c :rdfs/label "three"]])
      (let [b (theo/buffered base)
            g (theo/named-graph b :ex/g)]
        (is (= #{"one" "two"} (labels b))
            "it has the default graph")
        (is (= #{"three"} (labels g) (labels (theo/union-graph b)))
            "and the named graphs")
        (theo/transact! b [[:ex/d :rdfs/label "four"]])
        (theo/transact! g [[:ex/e :rdfs/label "five"]])
        (theo/retract! g [:ex/c '_ '_])
        (theo/transact! (theo/named-graph b :ex/new)
                        [[:ex/f :rdfs/label "six"]])
        (is (= #{"one" "two" "four"} (labels b)))
        (is (= #{"five"} (labels g)))
        (is (= #{"five" "six"} (labels (theo/union-graph b)))
            "a graph that is named later is in the union too")
        (is (= [{'?g :ex/g}]
               (theo/q b "SELECT ?g WHERE { GRAPH ?g { ex:e ?p ?o } }"))
            "a query sees the graph that a value was written to")
        (theo/update! b "CLEAR GRAPH ex:g")
        (is (empty? (labels g)))
        (is (= #{"one" "two"} (labels base)))
        (is (= #{"three"}
               (labels (theo/named-graph base :ex/g))
               (labels (theo/union-graph base)))
            "the db itself doesn't change")))))

(deftest origins
  (doseq [[kind base] (stores)]
    (testing kind
      (theo/transact! (theo/named-graph base :ex/g) data)
      (let [b      (theo/buffered base)
            origin (fn [db]
                     (:origins (meta (theo/entity db :ex/a {:origins true}))))]
        (is (= {:rdfs/label :ex/g}
               (origin (theo/union-graph base))
               (origin (theo/union-graph b)))
            "a value has the same origin in the union")
        (is (= (origin (theo/named-graph base :ex/g))
               (origin (theo/named-graph b :ex/g)))
            "and in its own graph")))))

(deftest layers
  (doseq [[kind base] (stores)]
    (testing kind
      (theo/transact! (theo/named-graph base :ex/g) data)
      (let [lower (theo/buffered base)
            upper (theo/buffered lower)
            in    (fn [db] (labels (theo/named-graph db :ex/g)))]
        (theo/transact! (theo/named-graph lower :ex/g)
                        [[:ex/c :rdfs/label "three"]])
        (theo/retract! (theo/named-graph upper :ex/g) [:ex/a '_ '_])
        (is (= #{"two" "three"} (in upper))
            "a buffered db of a buffered db reads through both")
        (is (= #{"one" "two" "three"} (in lower))
            "and leaves the one underneath as it was")
        (is (= #{"one" "two"} (in base)))))))

(deftest inference
  (let [reasoner (rules/reasoner
                   (rules/parse "@prefix ex: <http://example.com/>.
                                 [(?a ex:knows ?b) -> (?b ex:knows ?a)]"))]
    (doseq [[kind base] (stores)]
      (testing kind
        (let [b (theo/buffered base)]
          (theo/transact! (theo/named-graph b :ex/g)
                          [[:ex/a :ex/knows :ex/b]])
          (let [inf (theo/db (rules/inf-model reasoner (theo/union-graph b))
                             {:prefixes prefixes})]
            (is (= :ex/a (:ex/knows (theo/entity inf :ex/b)))
                "an inference Model infers from what the buffer holds")
            (is (= :ex/a @(future (:ex/knows (theo/entity inf :ex/b))))
                "also for another thread")
            (is (nil? (theo/entity (theo/union-graph base) :ex/a)))))))))

(deftest transactions
  (let [base (theo/db (TDB2Factory/createDataset) {:prefixes prefixes})
        g    (theo/named-graph base :ex/g)]
    (theo/transact! g data)
    (testing "a buffered db uses the transactions of its store"
      (let [b (theo/buffered g)]
        (is (identical? (txn/transactional g) (txn/transactional b)))
        (is (txn/buffering? b))
        (is (txn/buffering? (theo/buffered base)))
        (is (not (txn/buffering? g)))))
    (testing "a write to it is a read of the store"
      (txn/with-read-transaction base
        (let [b (theo/buffered g)
              d (theo/buffered base)]
          (theo/transact! b [[:ex/c :rdfs/label "three"]])
          (theo/transact! (theo/named-graph d :ex/g)
                          [[:ex/d :rdfs/label "four"]])
          (is (= #{"one" "two" "three"} (labels b)))
          (is (= #{"one" "two" "four"} (labels (theo/union-graph d)))))))
    (testing "another thread reads it in a transaction of its own"
      (let [b (theo/buffered g)
            d (theo/buffered base)]
        (theo/transact! b [[:ex/c :rdfs/label "three"]])
        (theo/transact! (theo/named-graph d :ex/g)
                        [[:ex/d :rdfs/label "four"]])
        (is (= #{"one" "two" "three"} @(future (labels b))))
        (is (= #{"one" "two" "four"}
               @(future (labels (theo/union-graph d)))))))
    (is (= #{"one" "two"} (labels g)))))
