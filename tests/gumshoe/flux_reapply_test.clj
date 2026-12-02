;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.flux-reapply-test
  "flux/reapply replaces the live objects of a HelmRelease that differ from
   what its release rendered, names them before the confirmation, keeps
   Helm's ownership on the replacement, refuses what it could not compare,
   skips a release whose objects all match, rehearses without acting, and
   verifies that the live objects match afterwards. The runs go through
   mutation/run-on! and the real flow against a fake cluster that answers
   from an atom and applies each kubectl replace it is fed."
  (:require [briko.json :as json]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.announce :as announce]
            [gumshoe.flow :as flow]
            [gumshoe.interact :as interact]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.mutation :as mutation]
            [gumshoe.mutation-books-test :as books]
            [gumshoe.outcome :as outcome]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.tools.flux-drift :as drift]
            [gumshoe.verify :as verify]))

(def ^:private book "tools/flux/runbooks/flux/reapply.clj")
(def ^:private hr-type "helmreleases.helm.toolkit.fluxcd.io")
(def ^:private ls-type "listenerset.gateway.networking.k8s.io")

(def ^:private helmrelease
  {:apiVersion "helm.toolkit.fluxcd.io/v2" :kind "HelmRelease"
   :metadata {:namespace "wiki" :name "wiki" :uid "hr-uid" :generation 1 :resourceVersion "10"}
   :spec {:interval "10m" :chart {:spec {:chart "wiki"}}}
   :status {:conditions [{:type "Ready" :status "True" :reason "UpgradeSucceeded" :message "ok"}]}})

(def ^:private manifest
  "What the release rendered: a ConfigMap and a ListenerSet whose listener
   is named https."
  (str "---\napiVersion: v1\nkind: ConfigMap\nmetadata:\n  name: wiki-config\ndata:\n  mode: fast\n"
       "---\napiVersion: gateway.networking.k8s.io/v1\nkind: ListenerSet\nmetadata:\n  name: wiki\n"
       "spec:\n  parentRef:\n    name: gateway\n    namespace: infra\n  listeners:\n"
       "  - name: https\n    hostname: wiki.example.org\n    port: 443\n    protocol: HTTPS\n"))

(def ^:private helm-ownership
  {:labels {:app.kubernetes.io/managed-by "Helm" :helm.toolkit.fluxcd.io/name "wiki"}
   :annotations {:meta.helm.sh/release-name "wiki" :meta.helm.sh/release-namespace "wiki"}})

(def ^:private configmap
  {:apiVersion "v1" :kind "ConfigMap"
   :metadata (merge {:namespace "wiki" :name "wiki-config" :uid "cm-uid" :resourceVersion "20"} helm-ownership)
   :data {:mode "fast"}})

(defn- listener-set
  "The live ListenerSet wiki/wiki with its listener named `listener`."
  [listener]
  {:apiVersion "gateway.networking.k8s.io/v1" :kind "ListenerSet"
   :metadata (merge {:namespace "wiki" :name "wiki" :uid "ls-uid" :resourceVersion "30" :generation 3} helm-ownership)
   :spec {:parentRef {:name "gateway" :namespace "infra" :kind "Gateway" :group "gateway.networking.k8s.io"}
          :listeners [{:name listener :hostname "wiki.example.org" :port 443 :protocol "HTTPS"
                       :allowedRoutes {:namespaces {:from "Same"}}}]}
   :status {:listeners [{:name listener}]}})

(def ^:private adopted
  "The cluster of an adopted host: the ListenerSet keeps the listener name
   the previous deployment system wrote, which no chart version rendered."
  {[hr-type "wiki"] helmrelease
   ["configmap" "wiki-config"] configmap
   [ls-type "wiki"] (listener-set "https-0")})

(defn- get-key
  "The [type name] a kubectl get in argv reads."
  [argv]
  (vec (take 2 (remove #(str/starts-with? % "-") (rest (drop-while #(not= "get" %) argv))))))

(defn- type-of
  "The type a replaced object is stored under in the fake cluster."
  [{:keys [kind]}]
  (case kind "ConfigMap" "configmap" "ListenerSet" ls-type))

(defn- answer
  "The fake cluster's answer to argv over state."
  [state argv]
  (let [{:keys [objects denied]} @state]
    (cond
      (= "helm" (first argv)) {:exit 0 :out manifest :err ""}
      (some #{"can-i"} argv) {:exit (if (some (set argv) (or denied #{})) 1 0) :out "yes" :err ""}
      (some #{"get"} argv) (let [o (get objects (get-key argv))]
                             (cond
                               (= :unanswered o) {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}
                               o {:exit 0 :out (json/write-string o) :err ""}
                               :else {:exit 0 :out "" :err ""}))
      :else {:exit 0 :out "" :err ""})))

(defn- replace!
  "Applies a kubectl replace fed `input` to state: the object as sent, with
   the resourceVersion bumped, or a conflict when the sent one is stale."
  [state input argv]
  (swap! state update :commands conj (vec argv))
  (let [o (json/parse-string input {:keys :keyword})
        k [(type-of o) (get-in o [:metadata :name])]
        current (get-in @state [:objects k])]
    (swap! state update :replaced conj o)
    (if (= (get-in o [:metadata :resourceVersion]) (get-in current [:metadata :resourceVersion]))
      (do (swap! state assoc-in [:objects k]
                 (update-in o [:metadata :resourceVersion] #(str (inc (parse-long %)))))
          {:exit 0 :out (str (str/lower-case (:kind o)) "/" (get-in o [:metadata :name]) " replaced") :err ""})
      {:exit 1 :out "" :err "Error from server (Conflict): the object has been modified"})))

(defn- run
  "Runs the book on wiki/wiki against a cluster holding objects, the
   operator confirming. Returns what it returned and printed, the
   confirmation, the replaced objects, the commands and the record."
  [objects & {:keys [dry-run? denied]}]
  (let [state (atom {:objects objects :replaced [] :commands [] :denied denied})
        confirmation (atom nil)
        record (outcome/fresh)
        eventually verify/eventually
        spec (books/load-spec book)]
    (shell/with-runner (commands/answering (fn [& argv] (swap! state update :commands conj (vec argv)) (answer state argv))
                                           (fn [input & argv] (replace! state input argv)))
      (with-redefs [kubectl/current-context (constantly "ctx")
                    kubectl/current-cluster (constantly "cluster")
                    announce/announce! (fn [_ _ message] message)
                    interact/confirm! (fn [c] (reset! confirmation c) true)
                    verify/eventually (fn [check] (eventually (assoc check :timeout 0)))]
        (let [out (java.io.StringWriter.)
              result (binding [*out* out *err* out
                               outcome/*record* record
                               flow/*dry-run* (boolean dry-run?)]
                       (mutation/run-on! spec "wiki/wiki" {} nil))]
          {:result result :out (text/strip-escapes (str out)) :confirmation @confirmation
           :replaced (:replaced @state) :objects (:objects @state) :commands (:commands @state)
           :record @record :spec spec})))))

(defn- replaces?
  "Whether argv is a kubectl replace."
  [argv]
  (some #{"replace"} argv))

;; --- the run --------------------------------------------------------------------------

(deftest it-replaces-the-object-that-differs-and-verifies-that-everything-matches
  (let [{:keys [result out confirmation replaced objects record]} (run adopted)]
    (is (true? result) out)
    (is (= ["wiki"] (map #(get-in % [:metadata :name]) replaced)) "only the ListenerSet differs, so only it is replaced")
    (is (= ["https"] (map :name (get-in objects [[ls-type "wiki"] :spec :listeners]))))
    (is (some #(str/includes? (str %) "replace ListenerSet wiki with what the release rendered - differs in spec.listeners[0].name")
              (:items confirmation))
        (pr-str confirmation))
    (is (not-any? #(str/includes? (str %) "ConfigMap") (:items confirmation)) "an object that matches is not named")
    (is (str/includes? out "verified: every object HelmRelease wiki/wiki rendered matches what is live") out)
    (is (true? (:verified record)))))

(deftest the-replacement-keeps-helms-ownership-and-the-live-identity
  (let [{:keys [replaced]} (run adopted)
        [sent] replaced]
    (is (= "30" (get-in sent [:metadata :resourceVersion])) "a replace of an object changed meanwhile conflicts")
    (is (= "ls-uid" (get-in sent [:metadata :uid])))
    (is (= "wiki" (get-in sent [:metadata :namespace])))
    (is (= (:labels helm-ownership) (get-in sent [:metadata :labels])))
    (is (= (:annotations helm-ownership) (get-in sent [:metadata :annotations])))
    (is (nil? (:status sent)))))

(deftest the-change-is-destructive
  (is (true? (get-in (books/load-spec book) [:confirm :destructive?]))))

(deftest a-release-whose-objects-all-match-is-skipped
  (let [matching (assoc adopted [ls-type "wiki"] (listener-set "https"))
        {:keys [result out confirmation commands]} (run matching)]
    (is (true? result) out)
    (is (nil? confirmation) "nothing is asked")
    (is (str/includes? out "skipped, already done") out)
    (is (not-any? replaces? commands))))

(deftest a-dry-run-names-the-replace-and-replaces-nothing
  (let [{:keys [out replaced commands objects]} (run adopted :dry-run? true)]
    (is (empty? replaced))
    (is (not-any? replaces? commands))
    (is (= "https-0" (get-in objects [[ls-type "wiki"] :spec :listeners 0 :name])))
    (is (str/includes? out "replace ListenerSet wiki") out)))

(deftest it-refuses-when-an-object-could-not-be-read
  (let [{:keys [result out confirmation replaced]} (run (assoc adopted ["configmap" "wiki-config"] :unanswered))]
    (is (false? result))
    (is (nil? confirmation))
    (is (empty? replaced))
    (is (str/includes? out "ConfigMap wiki-config could not be compared") out)))

(deftest it-refuses-a-rendered-object-that-is-not-live
  (let [{:keys [result out replaced]} (run (dissoc adopted ["configmap" "wiki-config"]))]
    (is (false? result))
    (is (empty? replaced))
    (is (str/includes? out "ConfigMap wiki-config is rendered but not live") out)))

(deftest it-refuses-when-the-user-may-not-update-an-object
  (let [{:keys [result out replaced]} (run adopted :denied #{ls-type})]
    (is (false? result))
    (is (empty? replaced))
    (is (str/includes? out "you may not update listenerset.gateway.networking.k8s.io wiki in namespace wiki") out)))

(deftest the-post-check-fails-closed
  (let [{:keys [spec]} (run adopted :dry-run? true)
        checks ((:verify spec) {:context "ctx" :target "wiki/wiki"
                                :comparison {:namespace "wiki"
                                             :documents [{:apiVersion "v1" :kind "ConfigMap" :metadata {:name "wiki-config"}}]}})]
    (is (= 1 (count checks)))
    (is (empty? (verify/fail-closed-findings checks)))))

;; --- the replacement, pure ------------------------------------------------------------

(deftest replacement-takes-the-rendered-fields-and-the-live-identity
  (let [doc {:apiVersion "v1" :kind "ConfigMap"
             :metadata {:name "c" :labels {:app "web"} :annotations {:note "rendered"}}
             :data {:mode "fast"}}
        live {:apiVersion "v1" :kind "ConfigMap"
              :metadata {:name "c" :namespace "apps" :uid "u" :resourceVersion "7" :generation 2
                         :managedFields [{:manager "helm"}] :creationTimestamp "2026-01-01T00:00:00Z"
                         :ownerReferences [{:kind "Thing" :name "o"}] :finalizers ["f"]
                         :labels {:app "old" :app.kubernetes.io/managed-by "Helm"}
                         :annotations {:meta.helm.sh/release-name "web"}}
              :data {:mode "slow" :extra "live only"}}]
    (is (= {:apiVersion "v1" :kind "ConfigMap"
            :metadata {:name "c" :namespace "apps" :uid "u" :resourceVersion "7"
                       :ownerReferences [{:kind "Thing" :name "o"}] :finalizers ["f"]
                       :labels {:app "web" :app.kubernetes.io/managed-by "Helm"}
                       :annotations {:meta.helm.sh/release-name "web" :note "rendered"}}
            :data {:mode "fast"}}
           (drift/replacement doc live)))))
