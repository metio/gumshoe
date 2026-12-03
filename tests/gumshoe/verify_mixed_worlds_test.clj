;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.verify-mixed-worlds-test
  "fail-closed-findings in mixed worlds: some reads of a check do not
   answer, some answer that nothing is there, some answer with the object.
   explore and silence-tipped are pure and are tested over model checks
   that read from a world map; the rest runs real post-checks built on
   gumshoe.reads against the scripted cluster."
  (:require [briko.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [gumshoe.reads :as reads]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

(def ^:private seed 20261203)

;; --- model checks ------------------------------------------------------------

(defn- model
  "A run function for explore: f judges a world through rd, which records
   the read k and returns the outcome the world names for it, :unanswered
   when it names none."
  [f]
  (fn [world]
    (let [made (atom [])
          rd (fn [k] (swap! made conj k) (get world k :unanswered))]
      {:held? (boolean (f rd)) :reads @made})))

(def ^:private three (constantly [:unanswered :absent :present]))

(defn- present? [rd k] (= :present (rd k)))

(defn- leaves
  ([f] (leaves f 6))
  ([f bound] (verify/explore (model f) three bound)))

(def ^:private falls-through
  "Serves through the routes when the ListenerSet is present, through the
   Ingress otherwise - also when the ListenerSet did not answer."
  (fn [rd] (if (present? rd :ls) (present? rd :route) (present? rd :ingress))))

(def ^:private guarded
  "falls-through with the ListenerSet's silence judged as such."
  (fn [rd] (case (rd :ls)
             :unanswered false
             :present (present? rd :route)
             :absent (present? rd :ingress))))

;; --- explore -----------------------------------------------------------------

(deftest a-check-that-reads-nothing-meets-one-world
  (is (= [{:world {} :held? true :reads []}] (leaves (constantly true))))
  (is (= [{:world {} :held? false :reads []}] (leaves (constantly false)))))

(deftest one-read-meets-each-of-its-outcomes
  (let [ls (leaves #(present? % :a))]
    (is (= [{:a :unanswered} {:a :absent} {:a :present}] (map :world ls)))
    (is (= [false false true] (map :held? ls)))
    (is (not-any? :truncated? ls))))

(deftest a-read-with-one-outcome-is-never-varied
  (let [ls (verify/explore (model #(present? % :ssh)) (constantly [:unanswered]) 6)]
    (is (= [{}] (map :world ls)) "it answers :unanswered in the one world there is")))

(deftest independent-reads-meet-every-combination
  (doseq [n [2 3 4]]
    (let [ks (map #(keyword (str "k" %)) (range n))
          ls (leaves (fn [rd] (every? #{:present} (mapv rd ks))))]
      (is (= (long (Math/pow 3 n)) (count ls)) (str n " reads"))
      (is (= (count ls) (count (distinct (map :world ls)))) "no world twice")
      (is (= 1 (count (filter :held? ls))) "only the world where every read is present holds"))))

(deftest a-read-made-only-on-one-branch-is-varied-only-there
  (let [ls (leaves falls-through)]
    (is (= 9 (count ls)) "ls:3 outcomes, each reading one sibling with 3 outcomes")
    (is (every? #(= 2 (count (:world %))) ls))
    (is (= #{#{:ls :ingress} #{:ls :route}} (set (map (comp set keys :world) ls))))))

(deftest the-bound-stops-varying-and-says-so
  (let [all-four (fn [rd] (every? #{:present} (mapv rd [:a :b :c :d])))]
    (testing "a bound of zero runs the check once, every read unanswered"
      (let [ls (leaves all-four 0)]
        (is (= [{}] (map :world ls)))
        (is (every? :truncated? ls))))
    (testing "a bound of two varies the first two reads only"
      (let [ls (leaves all-four 2)]
        (is (= 9 (count ls)))
        (is (every? #(= #{:a :b} (set (keys (:world %)))) ls))
        (is (every? :truncated? ls))
        (is (not-any? :held? ls) ":c and :d never answer")))
    (testing "a bound at the number of reads is not truncated"
      (is (not-any? :truncated? (leaves all-four 4))))
    (testing "a check that reads fewer reads than the bound is never truncated"
      (is (not-any? :truncated? (leaves #(present? % :a) 1))))))

;; --- silence-tipped ----------------------------------------------------------

(deftest no-leaves-tip-nothing
  (is (= [] (verify/silence-tipped []))))

(deftest a-fall-through-from-a-silent-read-is-tipped
  (let [[t & more] (verify/silence-tipped (leaves falls-through))]
    (is (= {:world {:ls :unanswered :ingress :present} :silent :ls :answered {:ls :present :route :absent}} t)
        "the counterexample with the fewest silent reads")
    (is (empty? more))))

(deftest a-check-that-judges-silence-as-such-is-not-tipped
  (is (= [] (verify/silence-tipped (leaves guarded)))))

(deftest a-disjunction-holds-whatever-the-silent-read-says
  (is (= [] (verify/silence-tipped (leaves (fn [rd] (or (present? rd :a) (present? rd :b)))))))
  (is (= [] (verify/silence-tipped (leaves (fn [rd] (or (present? rd :b) (present? rd :a))))))))

(deftest a-conjunction-of-presences-is-not-tipped
  (is (= [] (verify/silence-tipped (leaves (fn [rd] (and (present? rd :a) (present? rd :b))))))))

(deftest a-check-that-holds-on-silence-alone-is-tipped
  (testing "holds when the read did not answer, fails when it answered either way"
    (is (= [{:world {:a :unanswered} :silent :a :answered {:a :absent}}]
           (verify/silence-tipped (leaves #(= :unanswered (% :a)))))))
  (testing "a negation of a presence holds on silence and on absence, not on presence"
    (is (= [:a] (map :silent (verify/silence-tipped (leaves #(not (present? % :a)))))))))

(deftest a-held-world-without-a-silent-read-is-not-judged
  (is (= [] (verify/silence-tipped [{:world {:a :present} :held? true}
                                    {:world {:a :absent} :held? false}]))))

(deftest silence-must-agree-with-every-shared-read
  (testing "the answered world differs on a shared read, so it is no counterexample"
    (is (= [] (verify/silence-tipped [{:world {:a :unanswered :b :present} :held? true}
                                      {:world {:a :present :b :absent} :held? false}]))))
  (testing "one that agrees on every shared read is"
    (is (= 1 (count (verify/silence-tipped [{:world {:a :unanswered :b :present} :held? true}
                                            {:world {:a :present :b :absent} :held? false}
                                            {:world {:a :present :b :present} :held? false}]))))))

(defn- fall-through-over
  "Over n siblings: the first one present decides through its own target,
   and a sibling that did not answer is passed over."
  [n]
  (fn [rd]
    (loop [i 0]
      (cond
        (= i n) false
        (present? rd [:sibling i]) (present? rd [:target i])
        :else (recur (inc i))))))

(deftest a-fall-through-over-many-siblings-is-tipped-within-the-bound
  (doseq [n [2 3]]
    (is (seq (verify/silence-tipped (leaves (fall-through-over n)))) (str n " siblings")))
  (testing "a fall-through past the bound is not seen"
    (is (= [] (verify/silence-tipped (leaves (fall-through-over 2) 1))))))

;; strict decision trees: every read's silence ends the check in false
(def ^:private gen-tree
  (gen/recursive-gen
   (fn [inner]
     (gen/let [k (gen/elements [:a :b :c :d])
               absent inner
               present inner]
       [:read k absent present]))
   gen/boolean))

(defn- judge-tree
  [tree rd]
  (if (boolean? tree)
    tree
    (let [[_ k absent present] tree]
      (case (rd k)
        :unanswered false
        :absent (judge-tree absent rd)
        :present (judge-tree present rd)))))

(defn- lax-tree
  "The tree with every read's silence taken as its absence."
  [tree rd]
  (if (boolean? tree)
    tree
    (let [[_ k absent present] tree]
      (if (= :present (rd k)) (lax-tree present rd) (lax-tree absent rd)))))

(deftest a-check-that-fails-on-every-silence-is-never-tipped
  (let [r (tc/quick-check 300 (prop/for-all [tree gen-tree]
                                (empty? (verify/silence-tipped (leaves (partial judge-tree tree)))))
                          :seed seed)]
    (is (:pass? r) (pr-str (select-keys r [:shrunk :fail])))))

(deftest a-tipped-world-is-one-the-lax-reading-holds-and-the-strict-does-not
  ;; Every finding is sound: the check held on the world it names, and did
  ;; not hold on the answered world it names.
  (let [r (tc/quick-check 300 (prop/for-all [tree gen-tree]
                                (let [f (partial lax-tree tree)
                                      run (model f)]
                                  (every? (fn [{:keys [world silent answered]}]
                                            (and (:held? (run world))
                                                 (= :unanswered (get world silent))
                                                 (not= :unanswered (get answered silent))
                                                 (not (:held? (run answered)))))
                                          (verify/silence-tipped (leaves f)))))
                          :seed seed)]
    (is (:pass? r) (pr-str (select-keys r [:shrunk :fail]))))
  (testing "positive control: a lax tree that holds on silence and fails on presence is tipped"
    (is (seq (verify/silence-tipped (leaves (partial lax-tree [:read :a true false])))))))

;; --- answers -----------------------------------------------------------------

(def ^:private named ["kubectl" "--context=ctx" "get" "--namespace=web" "ingresses" "ing" "--ignore-not-found" "--output=json"])

(deftest the-outcomes-of-a-read
  (is (= [:unanswered :absent :present] (verify/read-outcomes named)))
  (is (= [:unanswered :absent :present] (verify/read-outcomes ["kubectl" "get" "pods" "--all-namespaces" "--output=json"])))
  (is (= [:unanswered :absent] (verify/read-outcomes ["kubectl" "get" "--raw" "/readyz"])))
  (is (= [:unanswered] (verify/read-outcomes ["kubectl" "delete" "pods" "p"])))
  (is (= [:unanswered] (verify/read-outcomes ["ssh" "host" "--" "ceph" "osd" "dump"]))))

(deftest a-present-object-is-the-object-the-read-named
  (let [o (json/parse-string (:out (verify/answer :present named)) {:keys :keyword})]
    (is (= {:name "ing" :namespace "web"} (:metadata o)))
    (is (= "ingresses" (:kind o))))
  (is (= "web" (-> (verify/answer :present ["kubectl" "get" "-n" "web" "pods" "p" "--output=json"])
                   :out (json/parse-string {:keys :keyword}) :metadata :namespace))
      "-n with its value apart")
  (is (= 1 (-> (verify/answer :present ["kubectl" "get" "pods" "--namespace=web" "--output=json"])
               :out (json/parse-string {:keys :keyword}) :items count))
      "a listing holds one object")
  (is (= "pods/p\n" (:out (verify/answer :present ["kubectl" "get" "pods" "p" "--output=name"]))))
  (is (= "p" (:out (verify/answer :present ["kubectl" "get" "pods" "p" "--output=jsonpath={.metadata.name}"]))))
  (testing "gumshoe.reads classifies it as present, and the absent answer as absent"
    (doseq [[outcome state] [[:present :present] [:absent :absent] [:unanswered :unread]]]
      (is (= state (shell/with-runner (commands/answering (fn [& argv] (verify/answer outcome (vec argv))))
                     (result/state-of (reads/namespaced-object "ctx" "web" "ingresses" "ing"))))
          (str outcome)))))

;; --- real post-checks ----------------------------------------------------------

(defn- ls-read [] (reads/namespaced-object "ctx" "web" "listenersets.gateway.networking.k8s.io" "ls"))
(defn- ingress-read [name] (reads/namespaced-object "ctx" "web" "ingresses" name))
(defn- route-read [name] (reads/namespaced-object "ctx" "web" "httproutes.gateway.networking.k8s.io" name))

(defn- serving-check
  "The host is served by every object serving it: the routes when the
   ListenerSet exists, the Ingress otherwise. guard-silence? decides
   whether a ListenerSet that did not answer yields nothing to verify or
   falls through to the Ingress."
  [description guard-silence?]
  {:description description
   :over (fn []
           (let [ls (ls-read)]
             (cond
               (and guard-silence? (reads/unread? ls)) []
               (reads/present? ls) [{:kind :route :name "r1"} {:kind :route :name "r2"}]
               (reads/present? (ingress-read "ing")) [{:kind :ingress :name "ing"}]
               :else [])))
   :each (fn [{:keys [kind name]}]
           (case kind
             :route (verify/object-holds? (reads/object! (route-read name)) #(seq (get-in % [:status :parents])))
             :ingress (reads/present? (ingress-read name))))})

(deftest a-quantified-check-that-falls-through-from-a-silent-read-is-reported
  (let [[finding & more] (verify/fail-closed-findings [(serving-check "served, falling through" false)])
        ls-argv (first (keys (:world finding)))]
    (is (= {:description "served, falling through" :answer :mixed} (select-keys finding [:description :answer])))
    (is (empty? more) "the uniform worlds see nothing wrong: that is what the mixed ones are for")
    (is (some #{"listenersets.gateway.networking.k8s.io"} (:silent finding)) "the ListenerSet's silence decided it")
    (is (= :unanswered (get (:world finding) (:silent finding))))
    (is (some #(and (some #{"ingresses"} (key %)) (= :present (val %))) (:world finding)) "it held on the Ingress")
    (is (= :present (get (:answered finding) (:silent finding))) "and failed once the ListenerSet answered")
    (is (vector? ls-argv))))

(deftest the-same-check-guarding-the-silent-read-passes
  (is (= [] (verify/fail-closed-findings [(serving-check "served" true)]))))

(deftest a-plain-check-that-falls-through-is-reported-too
  (let [check {:description "served (plain)"
               :check #(let [ls (ls-read)]
                         (if (reads/present? ls)
                           (verify/object-holds? (reads/object! (route-read "r1")) map?)
                           (reads/present? (ingress-read "ing"))))}]
    (is (= [:mixed] (map :answer (verify/fail-closed-findings [check]))))))

(deftest one-read-checks
  (testing "a presence fails closed in every world"
    (is (= [] (verify/fail-closed-findings [{:description "ing exists" :check #(reads/present? (ingress-read "ing"))}]))))
  (testing "a confirmed absence fails closed"
    (is (= [] (verify/fail-closed-findings [{:description "ing is gone" :verifies-absence? true
                                             :check #(reads/absent? (ingress-read "ing"))}]))))
  (testing "one read meets three worlds"
    (is (= 3 (count (verify/mixed-worlds {:description "ing exists" :check #(reads/present? (ingress-read "ing"))}))))))

(deftest many-read-checks
  (let [refs (map #(hash-map :type "secrets" :namespace "shop" :name (str "s" %)) (range 5))]
    (testing "every listed object gone, judged by gumshoe.reads, fails closed over five reads"
      (is (= [] (verify/fail-closed-findings [(reads/all-gone-check "ctx" refs)]))))
    (testing "every listed object present as a quantified check fails closed"
      (is (= [] (verify/fail-closed-findings [{:description "all present" :over refs
                                               :each #(reads/present? (reads/object "ctx" %))}]))))
    (testing "negating some-exist? is reported in the uniform world and per read"
      (is (= [:unanswered :mixed]
             (map :answer (verify/fail-closed-findings [{:description "none exists" :verifies-absence? true
                                                         :check #(not (reads/some-exist? "ctx" refs))}])))))))

(deftest a-quantified-check-over-a-listing
  (testing "each listed pod is judged by name"
    (is (= [] (verify/fail-closed-findings
               [{:description "every pod in web has a node"
                 :over #(map (fn [p] (get-in p [:metadata :name]))
                             (reads/items! (reads/listing "ctx" {:type "pods" :namespace "web"})))
                 :each #(verify/object-holds? (reads/object! (reads/namespaced-object "ctx" "web" "pods" %))
                                              (fn [p] (get-in p [:spec :nodeName])))}])))))

(deftest the-bound-of-fail-closed-findings
  (let [leading {:description "two reads before the fall-through"
                 :check #(and (reads/answered? (reads/namespaced-object "ctx" "web" "secrets" "a"))
                              (reads/answered? (reads/namespaced-object "ctx" "web" "secrets" "b"))
                              (let [ls (ls-read)]
                                (if (reads/present? ls)
                                  (reads/present? (route-read "r1"))
                                  (reads/present? (ingress-read "ing")))))}]
    (is (= [:mixed] (map :answer (verify/fail-closed-findings [leading]))) "seen within the default bound")
    (is (= [] (verify/fail-closed-findings [leading] {:max-reads 2})) "not seen when only the first two reads vary")
    (is (some :truncated? (verify/mixed-worlds leading 2)) "the worlds that reach the third read stop there")))

(deftest uniform-findings-come-before-the-mixed-one
  (is (= [:unanswered :absent :mixed]
         (map :answer (verify/fail-closed-findings
                       [{:description "holds unless the pod answers present"
                         :check #(not (reads/present? (reads/namespaced-object "ctx" "web" "pods" "p")))}])))))
