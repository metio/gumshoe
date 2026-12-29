;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tools.flux-storage-parts-test
  "The parts of the flux-storage steps a casebook calls on its own: owner
   discovery, the running-action judgement, the Helm-stamped workload and
   volume discovery, and the step fragments a caller titles, confirms and
   orders itself."
  (:require [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.change :as change]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.playbook :as playbook]
            [gumshoe.reads.result :as result]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.tools.flux :as flux]
            [gumshoe.tools.flux-storage :as storage]))

(def ^:private release
  {:metadata {:namespace "apps" :name "podinfo"}
   :spec {:interval "10m" :timeout "3m"}})

(defn- inventory
  [& ids] {:status {:inventory {:entries (mapv (fn [id] {:id id :v "v2"}) ids)}}})

(def ^:private listed (inventory "apps_podinfo_helm.toolkit.fluxcd.io_HelmRelease"))

(def ^:private kustomization
  (merge {:metadata {:namespace "flux-system" :name "apps"} :spec {:interval "5m"}} listed))

(def ^:private resourceset
  (merge {:metadata {:namespace "apps" :name "set"}} listed))

(defn- object
  [kind name & {:keys [release namespace spec] :or {namespace "apps"}}]
  {:kind kind
   :metadata (cond-> {:namespace namespace :name name}
               release (assoc :annotations {:meta.helm.sh/release-name release
                                            :meta.helm.sh/release-namespace namespace}))
   :spec spec})

(def ^:private template-sts
  (object "StatefulSet" "db" :release "podinfo"
          :spec {:volumeClaimTemplates [{:metadata {:name "data"}} {:metadata {:name "logs"}}]}))

(defn- fake-cluster
  "A kubectl that answers `get` from state, an atom of type -> objects. A type
   mapped to :fail does not answer, one mapped to :no-type is not served.
   `get secrets` answers the Helm storage listing under \"secrets\", a string."
  [state]
  (fn [& argv]
    (let [[type name] (rest (drop-while #(not= "get" %) argv))
          name (when-not (str/starts-with? (str name) "--") name)
          objects (get @state type)]
      (cond
        (= :fail objects) {:exit 1 :out "" :err "Unable to connect to the server"}
        (= :no-type objects) {:exit 1 :out "" :err (str "error: the server doesn't have a resource type \"" type "\"")}
        (= "secrets" type) {:exit 0 :out (or objects "") :err ""}
        name (if-let [o (first (filter #(= name (-> % :metadata :name)) objects))]
               {:exit 0 :out (json/write-string o) :err ""}
               {:exit 1 :out "" :err (str "Error from server (NotFound): " type " \"" name "\" not found")})
        :else {:exit 0 :out (json/write-string {:items (or objects [])}) :err ""}))))

(defn- state
  []
  {flux/helmrelease-type [release]
   flux/kustomization-type [kustomization]
   storage/resourceset-type []
   "deployments" [(object "Deployment" "web" :release "podinfo") (object "Deployment" "by-hand")]
   "statefulsets" [template-sts]
   "daemonsets" [] "jobs" [] "cronjobs" []
   "persistentvolumeclaims" [(object "PersistentVolumeClaim" "cache" :release "podinfo")
                             (object "PersistentVolumeClaim" "data-db-0")
                             (object "PersistentVolumeClaim" "logs-db-0")
                             (object "PersistentVolumeClaim" "data-db-extra")
                             (object "PersistentVolumeClaim" "unrelated")]})

(defn- quietly
  [f]
  (let [r (atom nil)]
    (with-out-str (binding [*err* *out*] (reset! r (f))))
    @r))

(defn- unread? [f]
  (try (f) false
       (catch clojure.lang.ExceptionInfo e (boolean (result/unread-exception? e)))))

;; --- owner discovery ---------------------------------------------------------------

(deftest one-owner-is-the-sole-owner-and-two-are-refused
  (let [ks {:kind "Kustomization" :namespace "flux-system" :name "apps"}
        rs {:kind "ResourceSet" :namespace "apps" :name "set"}]
    (is (nil? (storage/sole-owner [])))
    (is (= ks (storage/sole-owner [ks])))
    (is (nil? (storage/sole-owner [ks rs])) "two owners leave no owner to act on")
    (is (nil? (storage/owners-refusal [])))
    (is (nil? (storage/owners-refusal [ks])))
    (is (= "more than one object lists the HelmRelease in its inventory: Kustomization flux-system/apps, ResourceSet apps/set"
           (storage/owners-refusal [ks rs])))))

(deftest read-owners-finds-a-kustomization-or-a-resourceset-by-inventory
  (testing "a Kustomization"
    (shell/with-runner (commands/answering (fake-cluster (atom (state))))
      (is (= [["Kustomization" "flux-system" "apps"]]
             (map (juxt :kind :namespace :name) (storage/read-owners "ctx" release))))))
  (testing "a ResourceSet"
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state)
                                                                      flux/kustomization-type []
                                                                      storage/resourceset-type [resourceset]))))
      (is (= [["ResourceSet" "apps" "set"]]
             (map (juxt :kind :namespace :name) (storage/read-owners "ctx" release))))))
  (testing "a cluster that does not serve ResourceSets has none"
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) storage/resourceset-type :no-type))))
      (is (= 1 (count (storage/read-owners "ctx" release))))))
  (testing "a listing that did not answer throws rather than reading as no owner"
    (doseq [type [flux/kustomization-type storage/resourceset-type]]
      (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) type :fail))))
        (is (unread? #(storage/read-owners "ctx" release)) type)))))

;; --- the running-action predicate --------------------------------------------------

(deftest a-running-action-is-judged-from-the-revision-rows
  (let [now 10000
        row (fn [status at] {:namespace "apps" :release "podinfo" :status status :modified-at at})
        observed {:release release :release-name "podinfo"}]
    (is (true? (storage/quiet-revisions? [] release now)) "an empty storage is quiet")
    (is (true? (storage/quiet-revisions? [(row "deployed" now)] release now)))
    (is (true? (storage/quiet-revisions? [(row "pending-upgrade" (- now 181))] release now))
        "a pending revision older than spec.timeout is parked, not running")
    (is (false? (storage/quiet-revisions? [(row "pending-upgrade" (- now 60))] release now)))
    (is (false? (storage/quiet-revisions? nil release now)) "an unread storage is not quiet")
    (is (nil? (storage/action-running-refusal observed [(row "deployed" now)] now)))
    (is (= "the Helm storage cannot be read, so whether an action is running is unknown"
           (storage/action-running-refusal observed nil now)))
    (is (= "a Helm action on podinfo is running (a pending revision younger than spec.timeout, 180s) - refusing to act"
           (storage/action-running-refusal observed [(row "pending-install" (- now 5))] now)))))

(deftest quiet-reads-the-storage-now
  (let [listing (fn [status at] (str/join "\t" ["apps" "podinfo" status "2" (str at) "" ""]))
        observed {:release release :release-name "podinfo" :storage-namespace "apps"}
        now (quot (System/currentTimeMillis) 1000)]
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets" (listing "deployed" now)))))
      (is (true? (storage/quiet? "ctx" observed))))
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets" (listing "pending-upgrade" now)))))
      (is (false? (storage/quiet? "ctx" observed))))
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets" :fail))))
      (is (false? (storage/quiet? "ctx" observed)) "a storage read that did not answer is not quiet"))))

;; --- workload and volume discovery --------------------------------------------------

(deftest helm-stamps-name-the-release-and-its-namespace
  (is (true? (storage/released-by? "podinfo" "apps" (object "Deployment" "web" :release "podinfo"))))
  (is (false? (storage/released-by? "podinfo" "apps" (object "Deployment" "web" :release "other"))))
  (is (false? (storage/released-by? "podinfo" "apps" (object "Deployment" "web" :release "podinfo" :namespace "other"))))
  (is (false? (storage/released-by? "podinfo" "apps" (object "Deployment" "by-hand")))))

(deftest a-template-claim-is-template-statefulset-ordinal
  (is (storage/claimed-from-template? "data-db-0" [template-sts]))
  (is (storage/claimed-from-template? "logs-db-12" [template-sts]) "every template of the StatefulSet")
  (is (not (storage/claimed-from-template? "data-db-extra" [template-sts])) "the suffix must be an ordinal")
  (is (not (storage/claimed-from-template? "data-dbx-0" [template-sts])))
  (is (not (storage/claimed-from-template? "data-db-0" [])) "without the StatefulSet there is no tie")
  (is (not (storage/claimed-from-template? "data-dx-0" [(assoc-in template-sts [:metadata :name] "d.")]))
      "a name is matched literally, not as a pattern"))

(deftest read-release-objects-finds-stamped-workloads-and-every-claim
  (shell/with-runner (commands/answering (fake-cluster (atom (state))))
    (let [{:keys [workloads statefulsets volumes]} (storage/read-release-objects "ctx" "podinfo" "apps")]
      (is (= #{["deployments" "web"] ["statefulsets" "db"]} (set (map (juxt :type :name) workloads)))
          "the Deployment nobody stamped is not the release's")
      (is (every? #(nil? (:object %)) workloads) "the rows carry no object")
      (is (= ["db"] (map kubectl/name-of statefulsets)))
      (is (= ["cache" "data-db-0" "logs-db-0"] (sort (map :name volumes)))
          "the stamped claim and both volumeClaimTemplates' claims"))))

(deftest read-release-objects-keeps-template-claims-of-a-deleted-statefulset
  (let [cluster (atom (state))]
    (shell/with-runner (commands/answering (fake-cluster cluster))
      (let [before (storage/read-release-objects "ctx" "podinfo" "apps")]
        (swap! cluster assoc "statefulsets" [])
        (is (= ["cache"] (map :name (:volumes (storage/read-release-objects "ctx" "podinfo" "apps"))))
            "without what was seen, a template claim has nothing tying it to the release")
        (is (= ["cache" "data-db-0" "logs-db-0"]
               (sort (map :name (:volumes (storage/read-release-objects "ctx" "podinfo" "apps" (:statefulsets before)))))))))))

(deftest read-release-objects-refuses-to-read-an-unanswered-listing-as-empty
  (doseq [type ["deployments" "statefulsets" "cronjobs" "persistentvolumeclaims"]]
    (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) type :fail))))
      (is (unread? #(storage/read-release-objects "ctx" "podinfo" "apps")) type))))

;; --- the step fragments ---------------------------------------------------------------

(def ^:private builders
  {:suspend-owner storage/suspend-owner
   :suspend-release storage/suspend-release
   :delete-workloads storage/delete-workloads
   :delete-volumes storage/delete-volumes
   :delete-storage storage/delete-storage
   :resume-release storage/resume-release
   :resume-owner storage/resume-owner})

(def ^:private observe-nothing (fn [_ _] nil))

(deftest a-fragment-carries-no-title-and-no-confirmation-action
  (doseq [[k build] builders
          :let [fragment (build observe-nothing)]]
    (is (nil? (:title fragment)) k)
    (is (nil? (get-in fragment [:confirm :action])) k)
    (is (= storage/recovery (:recovery fragment)) k)
    (is (contains? (change/values fragment) :observed) k)))

(deftest the-deleting-fragments-are-destructive-and-the-switching-ones-are-not
  (is (= {:suspend-owner false :suspend-release false
          :delete-workloads true :delete-volumes true :delete-storage true
          :resume-release false :resume-owner false}
         (into {} (for [[k build] builders] [k (boolean (change/destructive? (build observe-nothing)))])))))

(deftest a-caller-cannot-confirm-a-deleting-fragment-with-a-keypress
  (doseq [k [:delete-workloads :delete-volumes :delete-storage]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (change/normalize (change/compose {:title "x" :confirm {:action "x" :destructive? false}}
                                                   ((builders k) observe-nothing))))
        k)))

(deftest a-caller-supplies-its-own-recovery
  (let [mine (fn [_] "mine")]
    (doseq [[k build] builders]
      (is (= mine (:recovery (build observe-nothing {:recovery mine}))) k))))

(deftest the-storage-fragment-takes-the-callers-item
  (let [fragment (storage/delete-storage observe-nothing {:item #(str "drop " %1 " from " %2)})]
    (is (= ["drop podinfo from apps"]
           ((:items fragment) {:observed {:release release :release-name "podinfo" :storage-namespace "apps"}})))))

(deftest every-fragment-observes-through-the-observer-it-was-given
  (let [calls (atom [])
        observe! (fn [context target] (swap! calls conj [context target]) {:release release})]
    (doseq [[k build] builders]
      (reset! calls [])
      (let [value (:observed (change/values (build observe!)))]
        (is (= {:release release} (value {:context "ctx" :target "apps/podinfo"})) k)
        (is (= [["ctx" "apps/podinfo"]] @calls) k)))))

(deftest a-deleting-fragment-refuses-an-unanswered-observation-and-a-running-action
  (let [now (quot (System/currentTimeMillis) 1000)
        observed {:release release :release-name "podinfo" :release-namespace "apps" :storage-namespace "apps"
                  :workloads [] :volumes []}]
    (doseq [k [:delete-workloads :delete-volumes :delete-storage]
            :let [refusal (:refusal ((builders k) observe-nothing))]]
      (testing (name k)
        (is (= change/unmet (quietly #(refusal {:context "ctx" :observed {:unread "boom"}}))))
        (is (= change/unmet (quietly #(refusal {:context "ctx" :observed nil}))))
        (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets"
                                                                          (str/join "\t" ["apps" "podinfo" "pending-upgrade" "2" (str now) "" ""])))))
          (is (= change/unmet (quietly #(refusal {:context "ctx" :observed observed})))))
        (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets" :fail))))
          (is (= change/unmet (quietly #(refusal {:context "ctx" :observed observed})))))
        (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state) "secrets"
                                                                          (str/join "\t" ["apps" "podinfo" "deployed" "2" (str now) "" ""])))))
          (is (nil? (quietly #(refusal {:context "ctx" :observed observed})))))))))

(deftest a-casebook-orders-its-own-steps-around-the-fragments
  (let [observe! (storage/observer)
        mine {:title "drop the database" :confirm {:action "drop it" :destructive? true}
              :effect (fn [_] [[:note "drop"]]) :no-verify "a sketch" :no-guard "a sketch"}
        steps [(storage/report-step observe!)
               (change/compose {:title "suspend" :confirm {:action "suspend the owner" :destructive? false}}
                               (storage/suspend-owner observe!))
               (change/compose {:title "volumes" :confirm {:action "delete volumes" :destructive? true}}
                               (storage/delete-volumes observe!))
               mine]]
    (is (= [:check :change :change :change] (map playbook/kind steps)))
    (is (= ["🔬 Read the HelmRelease, its owner and its storage" "suspend" "volumes" "drop the database"]
           (map :title steps)))
    (doseq [step (rest steps)]
      (is (map? (change/normalize step)) (:title step)))
    (is (= {:action "delete volumes" :destructive? true} (:confirm (nth steps 2)))
        "the caller's action, kept destructive by the fragment's marked effect")))

(deftest the-report-step-refuses-two-owners
  (shell/with-runner (commands/answering (fake-cluster (atom (assoc (state)
                                                                    storage/resourceset-type [resourceset]
                                                                    "secrets" ""))))
    (let [out (with-out-str (binding [*err* *out*]
                              (is (false? ((:check (storage/report-step (storage/observer)))
                                           {:context "ctx" :target "apps/podinfo"})))))]
      (is (str/includes? out "more than one object lists the HelmRelease") out))))

(deftest the-report-step-accepts-a-release-of-two-namespaces
  (let [split (assoc (state)
                     flux/helmrelease-type [{:metadata {:namespace "flux-system" :name "podinfo"}
                                             :spec {:interval "10m" :timeout "3m" :suspend true :targetNamespace "apps"}}]
                     flux/kustomization-type [(merge kustomization
                                                     (inventory "flux-system_podinfo_helm.toolkit.fluxcd.io_HelmRelease"))])]
    (doseq [secrets ["" (str/join "\t" ["flux-system" "apps-podinfo" "deployed" "1" "1000" "" ""])]]
      (shell/with-runner (commands/answering (fake-cluster (atom (assoc split "secrets" secrets))))
        (is (true? (quietly #((:check (storage/report-step (storage/observer)))
                              {:context "ctx" :target "flux-system/podinfo"})))
            "clearing the storage runs no helm uninstall, so the two namespaces do not matter to it")))))

(deftest reinstall-guidance-is-the-default-recovery-tail
  (let [observed {:release (assoc-in release [:spec :suspend] true)}]
    (is (= (storage/recovery-text "ctx" "apps/podinfo" observed)
           (storage/recovery-text "ctx" "apps/podinfo" observed storage/reinstall-guidance)))
    (is (str/ends-with? (storage/recovery-text "ctx" "apps/podinfo" observed ["the end"]) "\nthe end"))))
