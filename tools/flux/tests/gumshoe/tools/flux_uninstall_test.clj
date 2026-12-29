;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tools.flux-uninstall-test
  (:require [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.change :as change]
            [gumshoe.playbook :as playbook]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]
            [gumshoe.tools.flux :as flux]
            [gumshoe.tools.flux-storage :as storage]
            [gumshoe.tools.flux-uninstall :as uninstall]))

(def ^:private helmrelease flux/helmrelease-type)
(def ^:private kustomization flux/kustomization-type)

(def ^:private release
  {:metadata {:namespace "apps" :name "podinfo"}
   :spec {:interval "10m" :timeout "3m" :suspend true}
   :status {}})

(def ^:private owner
  {:kind "Kustomization" :type kustomization :namespace "flux-system" :name "apps"
   :object {:metadata {:namespace "flux-system" :name "apps"} :spec {:interval "5m" :suspend true}}})

(def ^:private rs-owner
  {:kind "ResourceSet" :type storage/resourceset-type :namespace "apps" :name "set"
   :object {:metadata {:namespace "apps" :name "set"
                       :annotations {:fluxcd.controlplane.io/reconcile "disabled"}}}})

(def ^:private full
  {:release release
   :release-name "podinfo" :release-namespace "apps" :storage-namespace "apps"
   :owners [owner] :owner owner :known-owner owner
   :workloads [{:type "deployments" :namespace "apps" :name "web"}
               {:type "statefulsets" :namespace "apps" :name "db"}]
   :volumes [{:type "persistentvolumeclaims" :namespace "apps" :name "data-db-0"}]})

(defn- ctx [observed] {:context "ctx" :target "apps/podinfo" :observed observed :timestamp "T"})

(defn- quietly
  [f]
  (let [r (atom nil)]
    (with-out-str (binding [*err* *out*] (reset! r (f))))
    @r))

;; --- the steps and their order --------------------------------------------------------

(def ^:private titles
  ["🔬 Read the HelmRelease, its owner and its storage"
   "⏸  Suspend the owner (Kustomization or ResourceSet) that renders the HelmRelease"
   "⏸  Suspend the HelmRelease and wait for a running action to finish"
   "🗑  Delete the release's workloads"
   "🗑  Delete the release's volumes"
   "🗑  Uninstall the Helm release"
   "🗑  Delete what is left of the Helm storage and confirm it is empty"])

(deftest the-steps-run-in-the-order-the-request-names
  (is (= titles (map :title (uninstall/steps))))
  (is (= [:after-suspend :after-workloads :after-volumes :after-uninstall :after-storage] uninstall/positions)))

(defn- plan-of [step observed]
  (vec ((:effect step) (ctx observed))))

(def ^:private suspend-patch "--patch={\"spec\":{\"suspend\":true}}")

(deftest the-plan-suspends-deletes-workloads-then-volumes-then-uninstalls
  (do
    (is (= [[[:kubectl "ctx" "-n" "flux-system" "patch" kustomization "apps" "--type=merge" suspend-patch]]
            [[:kubectl "ctx" "-n" "apps" "patch" helmrelease "podinfo" "--type=merge" suspend-patch]]
            [[:kubectl "ctx" "--namespace=apps" "delete" "deployments" "web" "--ignore-not-found" "--interactive=false" "--wait=false"]
             [:kubectl "ctx" "--namespace=apps" "delete" "statefulsets" "db" "--ignore-not-found" "--interactive=false" "--wait=false"]]
            [[:kubectl "ctx" "--namespace=apps" "delete" "persistentvolumeclaims" "data-db-0" "--ignore-not-found" "--interactive=false" "--wait=false"]]
            [[:cmd "helm" "--kube-context=ctx" "uninstall" "podinfo" "--namespace=apps" "--wait" "--timeout=180s"]]
            [[:kubectl "ctx" "--namespace=apps" "delete" "secrets" "--selector=owner=helm,name=podinfo" "--ignore-not-found" "--interactive=false"]]]
           (mapv #(plan-of % full) (filter :effect (uninstall/steps)))))))

(deftest workloads-are-deleted-before-volumes
  (let [steps (vec (filter :effect (uninstall/steps)))
        index (fn [re] (first (keep-indexed #(when (re-find re (:title %2)) %1) steps)))]
    (is (< (index #"workloads") (index #"volumes") (index #"Uninstall") (index #"storage")))))

(deftest nothing-is-ever-resumed
  (let [steps (uninstall/steps)
        plans (mapcat #(plan-of % full) (filter :effect steps))
        words (str/join " " (flatten plans))]
    (is (not-any? #(re-find #"(?i)resume" (str (:title %))) steps) "no step is titled as a resume")
    (is (not-any? #(re-find #"(?i)resume" (str (get-in % [:confirm :action]))) steps))
    (is (not (str/includes? words "\"suspend\":false")) words)
    (is (not (str/includes? words "reconcile=enabled")) words)
    (is (not (str/includes? words "requestedAt")) "no reconcile is requested")
    (is (not-any? #(contains? (change/values %) :timestamp) (filter :effect steps))
        "no step stamps a reconcile token, which only resume and reconcile builders declare")
    (is (re-find #"nothing is resumed" (get-in uninstall/playbook [:confirm :action])))))

(deftest every-changing-step-carries-the-uninstall-recovery
  (let [changes (filter :effect (uninstall/steps))]
    (is (= 6 (count changes)))
    (is (every? #(= uninstall/recovery (:recovery %)) changes))
    (is (= uninstall/recovery (:recovery uninstall/playbook)))))

(deftest the-playbook-confirms-destructively-and-the-volumes-again
  (is (true? (get-in uninstall/playbook [:confirm :destructive?])))
  (let [by-title (into {} (map (juxt :title identity) (uninstall/steps)))]
    (is (true? (get-in by-title ["🗑  Delete the release's volumes" :confirm :separately?])))
    (doseq [t (drop 3 titles)]
      (is (true? (change/destructive? (by-title t))) t))
    (doseq [t (take 2 (rest titles))]
      (is (not (change/destructive? (by-title t))) t))))

(deftest the-prerequisites-include-helm-and-every-delete-right
  (let [p (playbook/all-prerequisites uninstall/playbook)]
    (is (some #{"helm"} (:installed-tools p)))
    (is (= #{"deployments" "statefulsets" "daemonsets" "jobs" "cronjobs" "persistentvolumeclaims" "secrets"}
           (set (:kubectl-can-delete p))))
    (is (not-any? #{"secrets"} (:kubectl-can-get p)) "the storage is read in its own namespace only")))

;; --- the suspension refusal ---------------------------------------------------------------

(deftest a-suspended-release-and-owner-pass
  (is (nil? (uninstall/suspension-refusal full)))
  (is (nil? (uninstall/suspension-refusal (assoc full :owners [rs-owner] :owner rs-owner))))
  (is (nil? (uninstall/suspension-refusal (assoc full :owners [] :owner nil)))
      "a HelmRelease nothing lists has no owner to wait for"))

(deftest an-unsuspended-owner-is-refused
  (is (= "Kustomization flux-system/apps, which renders HelmRelease apps/podinfo, is not suspended - it would re-apply what this step removes"
         (uninstall/suspension-refusal (assoc full :owner (assoc-in owner [:object :spec :suspend] false)))))
  (is (= "ResourceSet apps/set, which renders HelmRelease apps/podinfo, is not suspended - it would re-apply what this step removes"
         (uninstall/suspension-refusal (assoc full :owners [rs-owner]
                                              :owner (assoc-in rs-owner [:object :metadata :annotations] {}))))))

(deftest an-unsuspended-release-is-refused
  (is (= "HelmRelease apps/podinfo is not suspended - helm-controller would install again what this step removes"
         (uninstall/suspension-refusal (assoc-in full [:release :spec :suspend] false))))
  (is (some? (uninstall/suspension-refusal (update-in full [:release :spec] dissoc :suspend)))))

(deftest two-owners-are-refused
  (is (str/starts-with? (uninstall/suspension-refusal (assoc full :owners [owner rs-owner] :owner nil))
                        "more than one object lists the HelmRelease")))

(deftest an-unanswered-observation-is-refused
  (is (= "the cluster did not answer, so whether the HelmRelease and its owner are suspended is unknown - boom"
         (uninstall/suspension-refusal {:unread "boom"})))
  (is (= "the HelmRelease cannot be read, so whether it is suspended is unknown"
         (uninstall/suspension-refusal nil))))

;; --- each deleting step's guard against a cluster -----------------------------------------

(defn- fake-cluster
  "A kubectl that answers `get` from state, an atom of type -> objects; a type
   mapped to :fail does not answer. `get secrets` answers the Helm storage
   listing held under \"secrets\" (a string, or :fail)."
  [state]
  (fn [& argv]
    (let [[type name] (rest (drop-while #(not= "get" %) argv))
          name (when-not (str/starts-with? (str name) "--") name)
          objects (get @state type)]
      (cond
        (= :fail objects) {:exit 1 :out "" :err "Unable to connect to the server"}
        (= "secrets" type) {:exit 0 :out (or objects "") :err ""}
        name (if-let [o (first (filter #(= name (-> % :metadata :name)) objects))]
               {:exit 0 :out (json/write-string o) :err ""}
               {:exit 1 :out "" :err (str "Error from server (NotFound): " type " \"" name "\" not found")})
        :else {:exit 0 :out (json/write-string {:items (or objects [])}) :err ""}))))

(def ^:private listed
  {:status {:inventory {:entries [{:id "apps_podinfo_helm.toolkit.fluxcd.io_HelmRelease" :v "v2"}]}}})

(defn- revision-row [status at]
  (str/join "\t" ["apps" "podinfo" status "2" (str at) "" ""]))

(defn- cluster-state
  "A suspended HelmRelease rendered by a suspended Kustomization, with a
   deployed revision, a Deployment and a StatefulSet whose template made a claim."
  []
  {helmrelease [{:metadata {:namespace "apps" :name "podinfo"} :spec {:timeout "3m" :interval "10m" :suspend true}}]
   kustomization [(merge {:metadata {:namespace "flux-system" :name "apps"} :spec {:interval "5m" :suspend true}} listed)]
   storage/resourceset-type []
   "deployments" [{:metadata {:namespace "apps" :name "web"
                              :annotations {:meta.helm.sh/release-name "podinfo" :meta.helm.sh/release-namespace "apps"}}}]
   "statefulsets" [{:metadata {:namespace "apps" :name "db"
                               :annotations {:meta.helm.sh/release-name "podinfo" :meta.helm.sh/release-namespace "apps"}}
                    :spec {:volumeClaimTemplates [{:metadata {:name "data"}}]}}]
   "daemonsets" [] "jobs" [] "cronjobs" []
   "persistentvolumeclaims" [{:metadata {:namespace "apps" :name "data-db-0"}}
                             {:metadata {:namespace "apps" :name "unrelated"}}]
   "secrets" (revision-row "deployed" 1000)})

(defn- refusal-at
  "What the refusal of `step` says against the cluster `state`, judged on the
   observation the step's own value takes: nil to run, :unmet for the generic
   refusal, or the reason."
  ([step state] (refusal-at step state "apps/podinfo"))
  ([step state target]
   (shell/with-runner (commands/answering (fake-cluster (atom state)))
     (let [c {:context "ctx" :target target}
           observed ((:observed (change/values step)) c)
           why (quietly #((:refusal step) (assoc c :observed observed)))]
       (if (= change/unmet why) :unmet why)))))

(defn- deleting-steps []
  (filter change/destructive? (filter :effect (uninstall/steps))))

(deftest every-deleting-step-runs-when-everything-is-suspended-and-quiet
  (doseq [step (deleting-steps)]
    (is (nil? (refusal-at step (cluster-state))) (:title step))))

(deftest every-deleting-step-refuses-while-the-owner-is-not-suspended
  (doseq [step (deleting-steps)]
    (is (str/includes? (str (refusal-at step (update-in (cluster-state) [kustomization 0 :spec] assoc :suspend false)))
                       "is not suspended - it would re-apply")
        (:title step))))

(deftest every-deleting-step-refuses-while-a-resourceset-owner-reconciles
  (let [rs (merge {:metadata {:namespace "apps" :name "set"}} listed)
        state (assoc (cluster-state) kustomization [] storage/resourceset-type [rs])]
    (doseq [step (deleting-steps)]
      (is (str/starts-with? (str (refusal-at step state)) "ResourceSet apps/set") (:title step))
      (is (nil? (refusal-at step (assoc state storage/resourceset-type
                                        [(assoc-in rs [:metadata :annotations] {:fluxcd.controlplane.io/reconcile "disabled"})])))
          (:title step)))))

(deftest every-deleting-step-refuses-while-the-helmrelease-is-not-suspended
  (doseq [step (deleting-steps)]
    (is (str/starts-with? (str (refusal-at step (update-in (cluster-state) [helmrelease 0 :spec] dissoc :suspend)))
                          "HelmRelease apps/podinfo is not suspended")
        (:title step))))

(deftest every-deleting-step-refuses-while-a-helm-action-is-running
  (let [now (quot (System/currentTimeMillis) 1000)]
    (doseq [step (deleting-steps)]
      (is (= :unmet (refusal-at step (assoc (cluster-state) "secrets" (revision-row "pending-upgrade" now)))) (:title step))
      (is (nil? (refusal-at step (assoc (cluster-state) "secrets" (revision-row "pending-upgrade" (- now 3600)))))
          (str (:title step) ": a parked revision is no running action")))))

(deftest every-deleting-step-refuses-on-a-read-that-did-not-answer
  (doseq [type [helmrelease kustomization storage/resourceset-type "deployments" "statefulsets" "persistentvolumeclaims" "secrets"]
          step (deleting-steps)]
    (is (= :unmet (refusal-at step (assoc (cluster-state) type :fail))) (str (:title step) " / " type))))

(deftest every-deleting-step-refuses-two-owners
  (let [state (assoc (cluster-state) storage/resourceset-type
                     [(merge {:metadata {:namespace "apps" :name "set"
                                         :annotations {:fluxcd.controlplane.io/reconcile "disabled"}}} listed)])]
    (doseq [step (deleting-steps)]
      (is (str/starts-with? (str (refusal-at step state)) "more than one object lists") (:title step)))))

(deftest the-volumes-step-finds-template-claims-after-the-statefulset-is-gone
  (let [state (atom (cluster-state))
        steps (vec (uninstall/steps))
        observe (fn [step] ((:observed (change/values step)) {:context "ctx" :target "apps/podinfo"}))]
    (shell/with-runner (commands/answering (fake-cluster state))
      (is (= #{"statefulsets/db" "deployments/web"}
             (set (map #(str (:type %) "/" (:name %)) (:workloads (observe (nth steps 3)))))))
      (swap! state assoc "statefulsets" [] "deployments" [])
      (is (= ["data-db-0"] (map :name (:volumes (observe (nth steps 4)))))
          "the claim the deleted StatefulSet made from its volumeClaimTemplate is still the release's"))))

;; --- a release whose storage and objects live in two namespaces ---------------------------

(defn- split-state
  "The cluster of a suspended HelmRelease flux-system/podinfo whose
   targetNamespace is apps, so Helm keeps the revisions of apps-podinfo in
   flux-system and its objects in apps. `secrets` is the storage listing."
  [secrets]
  (let [stamp {:meta.helm.sh/release-name "apps-podinfo" :meta.helm.sh/release-namespace "apps"}]
    (-> (cluster-state)
        (assoc helmrelease [{:metadata {:namespace "flux-system" :name "podinfo"}
                             :spec {:timeout "3m" :interval "10m" :suspend true :targetNamespace "apps"}}]
               "secrets" secrets)
        (assoc-in [kustomization 0 :status :inventory :entries 0 :id]
                  "flux-system_podinfo_helm.toolkit.fluxcd.io_HelmRelease")
        (assoc-in ["deployments" 0 :metadata :annotations] stamp)
        (assoc-in ["statefulsets" 0 :metadata :annotations] stamp))))

(def ^:private split-storages
  "The storage listings such a release is judged with: one deployed revision, and none."
  {"one revision" (str/join "\t" ["flux-system" "apps-podinfo" "deployed" "1" "1000" "" ""])
   "no revision" ""})

(defn- opening
  "What the book's opening step answers and prints against the cluster `state`."
  [state target]
  (shell/with-runner (commands/answering (fake-cluster (atom state)))
    (let [passed (atom nil)
          out (with-out-str
                (binding [*err* *out*]
                  (reset! passed ((:check (first (uninstall/steps))) {:context "ctx" :target target}))))]
      {:passed @passed :out out})))

(defn- names-the-limitation-and-the-path
  [text]
  (doseq [part ["HelmRelease flux-system/podinfo" "Helm storage in flux-system" "objects in apps"
                "helm uninstall takes one namespace" "helm-controller" "not suspended" "prunes"
                "volumeClaimTemplates" "holds no revision"]]
    (is (str/includes? text part) part)))

(deftest the-opening-step-refuses-a-release-of-two-namespaces
  (doseq [[storage secrets] split-storages]
    (testing storage
      (let [{:keys [passed out]} (opening (split-state secrets) "flux-system/podinfo")]
        (is (false? passed))
        (is (str/includes? out "refusing: HelmRelease flux-system/podinfo") out)
        (names-the-limitation-and-the-path out))))
  (is (true? (:passed (opening (cluster-state) "apps/podinfo")))))

(deftest every-deleting-step-refuses-a-release-of-two-namespaces
  (is (= 4 (count (deleting-steps))))
  (doseq [[storage secrets] split-storages
          step (deleting-steps)]
    (testing (str (:title step) " / " storage)
      (let [why (refusal-at step (split-state secrets) "flux-system/podinfo")]
        (is (vector? why))
        (names-the-limitation-and-the-path (str/join "\n" (when (vector? why) why)))))))

(deftest the-uninstall-fragment-refuses-a-release-of-two-namespaces-on-its-own
  (let [step (change/normalize
              (change/compose {:title "uninstall" :confirm {:action "uninstall" :destructive? true}}
                              (uninstall/uninstall (storage/observer))))]
    (doseq [[storage secrets] split-storages]
      (testing storage
        (names-the-limitation-and-the-path
         (str/join "\n" (let [why (refusal-at step (split-state secrets) "flux-system/podinfo")]
                           (when (vector? why) why))))))
    (is (nil? (refusal-at step (cluster-state))))))

(deftest the-namespaces-judgement-is-about-a-release-that-was-read
  (is (nil? (uninstall/namespaces-refusal full)))
  (is (nil? (uninstall/namespaces-refusal nil)))
  (is (nil? (uninstall/namespaces-refusal {:unread "boom"})))
  (names-the-limitation-and-the-path
   (str/join "\n" (uninstall/namespaces-refusal
                    {:release {:metadata {:namespace "flux-system" :name "podinfo"}}
                     :release-namespace "apps" :storage-namespace "flux-system"}))))

;; --- the uninstall ---------------------------------------------------------------------

(deftest the-uninstall-runs-helm-in-the-namespace-of-the-storage-and-the-objects
  (is (= ["helm" "--kube-context=ctx" "uninstall" "podinfo" "--namespace=apps" "--wait" "--timeout=180s"]
         (uninstall/uninstall-args "ctx" full)))
  (is (= "--timeout=300s" (last (uninstall/uninstall-args "ctx" (assoc full :release {:spec {}}))))
      "helm-controller's default timeout"))

(deftest the-uninstall-is-skipped-only-when-helm-holds-no-revision
  (is (true? (uninstall/uninstalled? [])))
  (is (false? (uninstall/uninstalled? [{:status "failed"}])))
  (is (false? (uninstall/uninstalled? nil)) "an unread storage is never done")
  (let [step (nth (vec (uninstall/steps)) 5)
        done? (fn [listing]
                (shell/with-runner (commands/answering (fake-cluster (atom (assoc (cluster-state) "secrets" listing))))
                  (boolean ((:done step) (ctx full)))))]
    (is (true? (done? "")))
    (is (false? (done? (revision-row "pending-install" 1000))))
    (is (false? (done? :fail)))))

(deftest the-uninstall-plan-is-helm-whatever-the-storage-holds
  (is (= [(into [:cmd] (uninstall/uninstall-args "ctx" full))]
         ((:effect (nth (vec (uninstall/steps)) 5)) (ctx full)))))

(deftest the-uninstall-is-done-when-no-revision-is-deployed
  (is (true? (uninstall/no-deployed-revision? [])))
  (is (true? (uninstall/no-deployed-revision? [{:status "uninstalling"}])))
  (is (false? (uninstall/no-deployed-revision? [{:status "deployed"}])))
  (is (false? (uninstall/no-deployed-revision? nil)) "an unread storage proves nothing"))

(deftest the-uninstall-post-check-reads-the-storage
  (let [step (nth (vec (uninstall/steps)) 5)
        checks (fn [listing]
                 (shell/with-runner (commands/answering (fake-cluster (atom (assoc (cluster-state) "secrets" listing))))
                   (mapv #(boolean ((:check %))) ((:verify step) (ctx full)))))]
    (is (= "🗑  Uninstall the Helm release" (:title step)))
    (is (= [false] (checks (revision-row "deployed" 1000))))
    (is (= [true] (checks "")))
    (is (= [false] (checks :fail)))))

;; --- recovery --------------------------------------------------------------------------

(deftest the-recovery-names-what-stays-suspended-and-no-resume
  (let [text (uninstall/recovery-text "apps/podinfo" full)]
    (is (str/starts-with? text "These stay suspended, as this book leaves them: HelmRelease apps/podinfo, Kustomization flux-system/apps.") text)
    (is (not (re-find #"(?i)resume" text)) text))
  (is (str/starts-with? (uninstall/recovery-text "apps/podinfo" (-> full
                                                                     (assoc-in [:release :spec :suspend] false)
                                                                     (assoc-in [:owner :object :spec :suspend] false)))
                        "Neither HelmRelease apps/podinfo nor its owner is suspended"))
  (is (str/includes? (uninstall/recovery-text "apps/podinfo" {:unread "boom"}) "is unknown"))
  (is (str/includes? (uninstall/recovery-text "apps/podinfo" nil) "cannot be read")))

;; --- a caller's steps --------------------------------------------------------------------

(def ^:private database-step
  {:title "🗑  Delete the Database Helm never stamped"
   :confirm {:action "delete the Database" :destructive? true}
   :items (fn [_] ["delete the Database"])
   :effect (fn [_] [[:note "delete"]])
   :no-verify "a fixture"
   :no-guard "a fixture"})

(deftest a-casebook-step-lands-at-its-position
  (let [steps (uninstall/steps {:after-volumes [database-step]})]
    (is (= (concat (take 5 titles) [(:title database-step)] (drop 5 titles)) (map :title steps))))
  (is (= (:title database-step) (:title (last (:steps (uninstall/playbook-with {:after-storage [database-step]})))))))

(deftest an-unknown-position-is-refused-when-the-steps-are-built
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a position of the flux-uninstall steps"
                        (uninstall/steps {:after-resume [database-step]}))))
