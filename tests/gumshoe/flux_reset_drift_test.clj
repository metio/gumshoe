;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.flux-reset-drift-test
  "flux/reset verifies by the token it stamped, so an already-Ready release
   does not verify before helm-controller handled the reset; flux/drift
   stops with the reason when the HelmRelease or Helm's manifest could not
   be read, instead of reporting no drift or an absent manifest."
  (:require [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [gumshoe.mutation-books-test :as books]
            [gumshoe.reads.result :as result]
            [gumshoe.tools.flux-drift :as drift]
            [gumshoe.runbook :as runbook]
            [gumshoe.shell :as shell]
            [gumshoe.streams-support :as streams]
            [gumshoe.testing.commands :as commands]
            [gumshoe.verify :as verify]))

(def ^:private token "2026-11-26T10:00:00Z")

(defn- helmrelease
  "A fake HelmRelease apps/web whose status is the ready status merged with status."
  [status]
  {:apiVersion "helm.toolkit.fluxcd.io/v2" :kind "HelmRelease"
   :metadata {:namespace "apps" :name "web" :uid "uid-web" :generation 1 :resourceVersion "100"}
   :spec {:interval "10m" :chart {:spec {:chart "web"}}}
   :status (merge {:observedGeneration 1
                   :conditions [{:type "Ready" :status "True" :reason "UpgradeSucceeded" :message "ok"}]}
                  status)})

;; --- flux/reset ------------------------------------------------------------------

(defn- reset-holds?
  "Whether flux/reset's post-check holds on one read of `release`."
  [release]
  (let [spec (books/load-spec "tools/flux/runbooks/flux/reset.clj")
        [{:keys [check]} & more] ((:verify spec) {:context "ctx" :target "apps/web" :timestamp token})]
    (is (empty? more))
    (shell/with-runner (commands/answering (fn [& _] {:exit 0 :out (json/write-string release) :err ""}))
      (verify/attempt check))))

(deftest reset-does-not-verify-a-release-that-was-already-ready
  (is (false? (reset-holds? (helmrelease {})))
      "Ready without lastHandledReconcileAt says nothing about the reset")
  (is (false? (reset-holds? (helmrelease {:lastHandledReconcileAt "2026-11-01T00:00:00Z"})))
      "a token from an earlier request is not this run's"))

(deftest reset-verifies-once-the-token-is-handled-and-ready
  (is (true? (reset-holds? (helmrelease {:lastHandledReconcileAt token}))))
  (is (true? (reset-holds? (helmrelease {:lastHandledReconcileAt token :lastHandledResetAt token})))))

(deftest reset-does-not-verify-a-reset-the-controller-did-not-handle
  (is (false? (reset-holds? (helmrelease {:lastHandledReconcileAt token
                                          :lastHandledResetAt "2026-11-01T00:00:00Z"}))))
  (is (false? (reset-holds? (assoc-in (helmrelease {:lastHandledReconcileAt token})
                                      [:status :conditions 0 :status] "False")))
      "a handled reset whose release failed again is not verified"))

(deftest reset-does-not-verify-on-a-read-that-did-not-answer
  (let [spec (books/load-spec "tools/flux/runbooks/flux/reset.clj")
        [{:keys [check]}] ((:verify spec) {:context "ctx" :target "apps/web" :timestamp token})]
    (shell/with-runner (commands/answering (fn [& _] {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}))
      (is (not (true? (verify/attempt check)))))))

;; --- flux/drift ------------------------------------------------------------------

(defn- compare-release
  "The compare-release function of the flux/drift book, loaded from its source file."
  []
  (binding [runbook/*loading* true]
    (load-file "tools/flux/runbooks/flux/drift.clj"))
  (requiring-resolve 'runbooks.flux.drift/compare-release))

(defn- drift
  "{:result :err :calls} of comparing apps/web against shell answers from
   `answer`, given each argv."
  [answer]
  (let [calls (atom [])
        f (compare-release)]
    (shell/with-runner (commands/answering (fn [& argv] (swap! calls conj (vec argv)) (answer (vec argv)))
                                           (fn [& _] {:exit 0 :out "" :err ""}))
      (let [{:keys [result err out]} (streams/separated #(f "ctx" "apps/web"))]
        {:result result :printed (str err out) :calls @calls}))))

(defn- helm?
  "True when argv is a helm invocation."
  [argv] (= "helm" (first argv)))

(deftest drift-stops-when-the-helmrelease-read-did-not-answer
  (let [{:keys [result printed calls]} (drift (fn [_] {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}))]
    (is (false? result))
    (is (str/includes? printed "could not read HelmRelease apps/web"))
    (is (str/includes? printed "i/o timeout"))
    (is (not (str/includes? printed "no drift")))
    (is (not-any? helm? calls) "helm never runs with names nobody read")))

(deftest drift-stops-when-the-helmrelease-is-gone
  (let [{:keys [result printed calls]}
        (drift (fn [_] {:exit 1 :out "" :err "Error from server (NotFound): helmreleases.helm.toolkit.fluxcd.io \"web\" not found"}))]
    (is (false? result))
    (is (str/includes? printed "HelmRelease apps/web no longer exists"))
    (is (not (str/includes? printed "no drift")))
    (is (not-any? helm? calls))))

(deftest drift-reports-helms-error-rather-than-an-absent-manifest
  (let [{:keys [result printed calls]}
        (drift (fn [argv] (if (helm? argv)
                            {:exit 1 :out "" :err "Error: Kubernetes cluster unreachable"}
                            {:exit 0 :out (json/write-string (helmrelease {})) :err ""})))]
    (is (false? result))
    (is (str/includes? printed "helm get manifest web in apps failed: Error: Kubernetes cluster unreachable"))
    (is (not (str/includes? printed "has no manifest")))
    (is (some #(and (helm? %) (some #{"web"} %) (some #{"apps"} %)) calls))))

(deftest drift-names-an-empty-manifest-as-absent
  (let [{:keys [result printed]}
        (drift (fn [argv] (if (helm? argv)
                            {:exit 0 :out "" :err ""}
                            {:exit 0 :out (json/write-string (helmrelease {})) :err ""})))]
    (is (false? result))
    (is (str/includes? printed "helm has no manifest for release web in apps"))))

;; --- flux/drift: comparing every object ----------------------------------------

(def ^:private manifest
  "A release apps/web that renders a ConfigMap, a Deployment and a Secret."
  (str "---\napiVersion: v1\nkind: ConfigMap\nmetadata:\n  name: web-config\n  labels:\n    app.kubernetes.io/name: web\n"
       "data:\n  mode: fast\n"
       "---\napiVersion: apps/v1\nkind: Deployment\nmetadata:\n  name: web\n  namespace: apps\n"
       "spec:\n  replicas: 2\n  template:\n    spec:\n      containers:\n      - name: web\n        image: web:1.0\n"
       "---\napiVersion: v1\nkind: Secret\nmetadata:\n  name: web-token\nstringData:\n  token: s3cret\n"))

(def ^:private live
  "The live objects as the cluster holds them when nothing drifted: with
   the fields the API server adds on top of what the manifest sets."
  {["configmap.v1." "web-config"] {:apiVersion "v1" :kind "ConfigMap"
                               :metadata {:namespace "apps" :name "web-config" :uid "u1" :resourceVersion "7"
                                          :labels {:app.kubernetes.io/name "web" :helm.sh/chart "web-1.0"}}
                               :data {:mode "fast"}}
   ["deployment.v1.apps" "web"] {:apiVersion "apps/v1" :kind "Deployment"
                              :metadata {:namespace "apps" :name "web" :uid "u2" :generation 4}
                              :spec {:replicas 2 :revisionHistoryLimit 10
                                     :template {:spec {:containers [{:name "web" :image "web:1.0"
                                                                     :imagePullPolicy "IfNotPresent"}]
                                                       :restartPolicy "Always"}}}
                              :status {:readyReplicas 2}}
   ["secret.v1." "web-token"] {:apiVersion "v1" :kind "Secret"
                           :metadata {:namespace "apps" :name "web-token" :uid "u3"}
                           :data {:token "czNjcmV0"} :type "Opaque"}})

(defn- get-key
  "The [type name] a kubectl get in argv reads."
  [argv]
  (vec (take 2 (remove #(str/starts-with? % "-") (rest (drop-while #(not= "get" %) argv))))))

(defn- cluster
  "Answers the HelmRelease, Helm's manifest (the three-object one unless
   another is given) and the live objects in objects, keyed by [type name]:
   an object as JSON, :unanswered as a connection timeout, :unserved as
   kubectl's missing-type error, an absent key as nothing
   (--ignore-not-found)."
  ([objects] (cluster manifest objects))
  ([rendered objects]
   (fn [argv]
     (cond
       (helm? argv) {:exit 0 :out rendered :err ""}
       (some #{"helmreleases.helm.toolkit.fluxcd.io"} argv) {:exit 0 :out (json/write-string (helmrelease {})) :err ""}
       (some #(str/starts-with? % "--raw") argv)
       (if-let [o (get objects [:raw (last argv)])]
         o
         {:exit 1 :out "" :err "Error from server (NotFound): the server could not find the requested resource"})
       :else (let [[type :as k] (get-key argv)
                   o (get objects k)]
               (cond
                 (= :unanswered o) {:exit 1 :out "" :err "Unable to connect to the server: i/o timeout"}
                 (= :unserved o) {:exit 1 :out ""
                                  :err (format "error: the server doesn't have a resource type \"%s\"" (first (str/split type #"\.")))}
                 o {:exit 0 :out (json/write-string o) :err ""}
                 :else {:exit 0 :out "" :err ""}))))))

(deftest drift-reports-no-differences-only-when-every-object-matches
  (let [{:keys [result printed calls]} (drift (cluster live))]
    (is (true? result) printed)
    (is (str/includes? printed "no differences: each of the 3 objects the release applied matches what is live") printed)
    (is (= #{["configmap.v1." "web-config"] ["deployment.v1.apps" "web"] ["secret.v1." "web-token"]}
           (set (keep #(when (some #{"--show-managed-fields"} %) (get-key %)) calls)))
        "every object of the manifest is read")))

(deftest drift-names-a-field-that-differs-even-when-kubectl-diff-shows-nothing
  (let [{:keys [result printed]} (drift (cluster (assoc-in live [["deployment.v1.apps" "web"] :spec :template :spec :containers 0 :image] "web:0.9")))]
    (is (true? result) "the comparison finished; the difference is its answer")
    (is (str/includes? printed "Deployment apps/web differs:") printed)
    (is (str/includes? printed "spec.template.spec.containers[0].image: rendered \"web:1.0\", live \"web:0.9\"") printed)
    (is (not (str/includes? printed "no differences")) printed)))

(deftest drift-names-a-rendered-object-that-is-not-live
  (let [{:keys [printed]} (drift (cluster (dissoc live ["configmap.v1." "web-config"])))]
    (is (str/includes? printed "ConfigMap web-config: rendered, but not live") printed)
    (is (not (str/includes? printed "no differences")) printed)))

(deftest drift-fails-closed-when-an-object-could-not-be-read
  (let [{:keys [result printed]} (drift (cluster (assoc live ["deployment.v1.apps" "web"] :unanswered ["deployment.apps" "web"] :unanswered)))]
    (is (false? result))
    (is (str/includes? printed "Deployment apps/web: NOT compared") printed)
    (is (str/includes? printed "1 of the 3 objects were NOT compared") printed)
    (is (not (str/includes? printed "no differences")) printed)))

;; --- flux/drift: a release whose cluster state could not be determined -----------

(def ^:private state-error-message
  "Could not determine release state: unable to determine cluster state: ListenerSet/apps/web dry-run failed (Invalid): spec.listeners: Invalid value: Combination of port, protocol and hostname must be unique for each listener")

(def ^:private state-error-release
  "Request d8d03630's reproduction (test-tenant-hedgedoc-migration-2 on
   kube.bastelgenosse.de, 2026-12-02), renamed to apps/web: Ready=False
   StateError and Drifted=False NoDriftDetected at the same time."
  (helmrelease {:conditions [{:type "Ready" :status "False" :reason "StateError" :message state-error-message}
                             {:type "Drifted" :status "False" :reason "NoDriftDetected"
                              :message "No drift detected against the cluster state"}]}))

(def ^:private listenerset-manifest
  "The chart renders the listener https."
  (str "---\napiVersion: gateway.networking.k8s.io/v1\nkind: ListenerSet\nmetadata:\n  name: web\n"
       "spec:\n  parentRef:\n    name: main\n  listeners:\n  - name: https\n    port: 443\n    protocol: HTTPS\n"
       "    hostname: web.example.org\n"))

(defn- listenerset-live
  "The live ListenerSet with its only listener named listener."
  [listener]
  {:apiVersion "gateway.networking.k8s.io/v1" :kind "ListenerSet"
   :metadata {:namespace "apps" :name "web" :uid "u9"}
   :spec {:parentRef {:name "main" :group "gateway.networking.k8s.io" :kind "Gateway"}
          :listeners [{:name listener :port 443 :protocol "HTTPS" :hostname "web.example.org"}]}})

(defn- listenerset-cluster
  "Answers release as the HelmRelease, the ListenerSet manifest as Helm's,
   and live as the ListenerSet."
  [release live]
  (fn [argv]
    (cond
      (helm? argv) {:exit 0 :out listenerset-manifest :err ""}
      (some #{"helmreleases.helm.toolkit.fluxcd.io"} argv) {:exit 0 :out (json/write-string release) :err ""}
      (= ["listenerset.v1.gateway.networking.k8s.io" "web"] (get-key argv)) {:exit 0 :out (json/write-string live) :err ""}
      :else {:exit 0 :out "" :err ""})))

(deftest drift-names-the-listener-a-release-in-state-error-renamed
  (let [{:keys [printed]} (drift (listenerset-cluster state-error-release (listenerset-live "https-0")))]
    (is (str/includes? printed "apps/web could not determine its cluster state, so its Drifted condition says nothing") printed)
    (is (str/includes? printed state-error-message) "Ready's message is quoted")
    (is (str/includes? printed "spec.listeners[0].name: rendered \"https\", live \"https-0\"") printed)
    (is (not (str/includes? printed "reports no drift")) printed)
    (is (not (str/includes? printed "no differences")) printed)))

(deftest drift-never-reports-a-release-in-state-error-as-matching
  (testing "every object matches, but helm-controller compared nothing"
    (let [{:keys [result printed]} (drift (listenerset-cluster state-error-release (listenerset-live "https")))]
      (is (false? result))
      (is (str/includes? printed "not a verdict on the release") printed)
      (is (str/includes? printed state-error-message) printed)
      (is (not (str/includes? printed "no differences")) printed)))
  (testing "the positive control: a Ready release whose objects match reports no differences"
    (let [{:keys [result printed]} (drift (listenerset-cluster (helmrelease {}) (listenerset-live "https")))]
      (is (true? result) printed)
      (is (str/includes? printed "reports no drift - diffing anyway") printed)
      (is (str/includes? printed "no differences: each of the 1 objects") printed))))

(defn- drift-book-var
  [sym]
  (binding [runbook/*loading* true]
    (load-file "tools/flux/runbooks/flux/drift.clj"))
  (requiring-resolve (symbol "runbooks.flux.drift" (name sym))))

(deftest drift-state-reads-ready-before-drifted
  (let [drift-state (drift-book-var 'drift-state)]
    (is (= {:state :undetermined :message state-error-message} (drift-state state-error-release)))
    (is (= :drifted (:state (drift-state (helmrelease {:conditions [{:type "Ready" :status "True" :reason "UpgradeSucceeded"}
                                                                     {:type "Drifted" :status "True" :message "ConfigMap web changed"}]})))))
    (is (= :not-drifted (:state (drift-state (helmrelease {})))))
    (testing "another Ready=False reason leaves Drifted to speak"
      (is (= :drifted (:state (drift-state (helmrelease {:conditions [{:type "Ready" :status "False" :reason "UpgradeFailed"}
                                                                       {:type "Drifted" :status "True"}]}))))))))

(deftest the-picker-lists-a-release-in-state-error-after-the-drifted-ones
  (let [drifted-first (drift-book-var 'drifted-first)
        named (fn [n release] (assoc-in release [:metadata :name] n))
        releases [(named "calm" (helmrelease {}))
                  (named "stuck" state-error-release)
                  (named "moved" (helmrelease {:conditions [{:type "Ready" :status "True"} {:type "Drifted" :status "True"}]}))]]
    (shell/with-runner (commands/answering (fn [& _] {:exit 0 :out (json/write-string {:items releases}) :err ""}))
      (is (= ["apps/moved" "apps/stuck" "apps/calm"] (drifted-first "ctx"))))))

(deftest drift-never-shows-a-secrets-values
  (let [{:keys [printed]} (drift (cluster (assoc-in live [["secret.v1." "web-token"] :data :token] "b3RoZXI=")))]
    (is (str/includes? printed "Secret web-token differs:") printed)
    (is (str/includes? printed "data.token: rendered (hidden), live (hidden)") printed)
    (is (not (str/includes? printed "s3cret")) printed)
    (is (not (str/includes? printed "b3RoZXI=")) printed)))

(deftest drift-refuses-a-manifest-whose-objects-it-cannot-name
  (let [{:keys [result printed]}
        (drift (fn [argv] (if (helm? argv)
                            {:exit 0 :out "apiVersion: v1\nkind: ConfigMap\n" :err ""}
                            {:exit 0 :out (json/write-string (helmrelease {})) :err ""})))]
    (is (false? result))
    (is (str/includes? printed "could not compare the release: a document of the manifest names no kind and name") printed)
    (is (not (str/includes? printed "no differences")) printed)))

;; --- gumshoe.tools.flux-drift, pure ---------------------------------------------

(deftest differences-compare-only-what-the-manifest-sets
  (doseq [[label rendered live =>]
          [["an added field is no difference" {:a 1} {:a 1 :b 2} []]
           ["a changed value" {:a 1} {:a 2} [{:path [:a] :rendered 1 :live 2}]]
           ["a missing field" {:a {:b "x"}} {:a {}} [{:path [:a :b] :rendered "x" :live nil}]]
           ["numbers by value" {:cpu 1} {:cpu 1.0} []]
           ["a list of another length" {:l [1 2]} {:l [1]} [{:path [:l] :rendered [1 2] :live [1]}]]
           ["list elements in turn" {:l [{:n "a" :v 1}]} {:l [{:n "a" :v 2 :extra true}]} [{:path [:l 0 :v] :rendered 1 :live 2}]]
           ["an empty map matches an absent one" {:a {}} {} []]
           ["a nil matches an absent one" {:a nil} {} []]
           ["a map where a value is live" {:a {:b 1}} {:a "x"} [{:path [:a] :rendered {:b 1} :live "x"}]]]]
    (testing label
      (is (= => (drift/differences rendered live))))))

(deftest compare-object-never-counts-an-uncompared-object-as-matching
  (let [doc {:apiVersion "example.com/v1" :kind "Widget" :metadata {:name "w"}}
        ref {:type "widget.example.com" :namespace "apps" :name "w"}]
    (is (= :unchecked (:state (drift/compare-object doc (result/absent ref {:unserved true})))))
    (is (= :missing (:state (drift/compare-object doc (result/absent ref)))))
    (is (= :unread (:state (drift/compare-object doc (result/unread ref "i/o timeout")))))
    (is (= :matches (:state (drift/compare-object doc (result/present ref {:object (assoc doc :status {})}))))))
  (doseq [[label states =>] [["all match" [:matches :matches] :matches]
                             ["one differs" [:matches :differs] :differs]
                             ["one missing" [:missing :matches] :differs]
                             ["one unread" [:matches :differs :unread] :not-compared]
                             ["one unchecked" [:matches :unchecked] :not-compared]
                             ["nothing compared" [] :not-compared]]]
    (testing label
      (is (= => (drift/verdict (mapv #(hash-map :state %) states)))))))

(deftest a-secrets-string-data-is-compared-as-the-data-it-becomes
  (is (= [] (drift/differences (drift/rendered-object {:apiVersion "v1" :kind "Secret" :stringData {:token "s3cret"}})
                               {:apiVersion "v1" :kind "Secret" :data {:token "czNjcmV0"}}))))

;; --- flux/drift: quantities and versions ----------------------------------------

(deftest quantities-on-quantity-paths-compare-by-amount
  (doseq [[label rendered live]
          [["limits written in other units" {:spec {:resources {:limits {:cpu 1 :memory "1024Mi"}}}}
            {:spec {:resources {:limits {:cpu "1" :memory "1Gi"}}}}]
           ["requests in millicores" {:resources {:requests {:cpu "1000m"}}} {:resources {:requests {:cpu "1"}}}]
           ["a YAML double" {:resources {:requests {:cpu 0.5}}} {:resources {:requests {:cpu "500m"}}}]
           ["the micro suffix the API server emits" {:resources {:requests {:cpu "0.0001"}}} {:resources {:requests {:cpu "100u"}}}]
           ["an emptyDir sizeLimit" {:emptyDir {:sizeLimit "1024Mi"}} {:emptyDir {:sizeLimit "1Gi"}}]
           ["a ResourceQuota's hard" {:spec {:hard {:requests.cpu "1000m"}}} {:spec {:hard {:requests.cpu "1"}}}]
           ["a LimitRange's max" {:spec {:limits [{:max {:memory "1024Mi"}}]}} {:spec {:limits [{:max {:memory "1Gi"}}]}}]]]
    (testing label
      (is (= [] (drift/differences rendered live))))))

(deftest a-changed-quantity-still-differs
  (is (= 1 (count (drift/differences {:resources {:limits {:cpu "1"}}} {:resources {:limits {:cpu "2"}}}))))
  (is (= 1 (count (drift/differences {:resources {:limits {:memory "8Ei"}}}
                                     {:resources {:limits {:memory "9223372036854775807"}}})))
      "an exact comparison, where doubles would call them equal"))

(deftest strings-elsewhere-keep-exact-comparison
  (doseq [[label rendered live]
          [["ConfigMap data" {:data {:size "1k"}} {:data {:size "1000"}}]
           ["a label" {:metadata {:labels {:v "1.10"}}} {:metadata {:labels {:v "1.1"}}}]
           ["an env value" {:env [{:name "N" :value "01"}]} {:env [{:name "N" :value "1"}]}]]]
    (testing label
      (is (= 1 (count (drift/differences rendered live)))))))

(def ^:private virtualservice-manifest
  (str "---\napiVersion: networking.istio.io/v1beta1\nkind: VirtualService\nmetadata:\n  name: web\n"
       "spec:\n  hosts:\n  - web.example.org\n"))

(defn- virtualservice
  [version]
  {:apiVersion (str "networking.istio.io/" version) :kind "VirtualService"
   :metadata {:namespace "apps" :name "web" :uid "u5"}
   :spec {:hosts ["web.example.org"]}})

(deftest drift-reads-a-claimed-object-at-the-version-the-manifest-renders
  (let [{:keys [result printed]}
        (drift (cluster virtualservice-manifest
                        {["virtualservice.v1beta1.networking.istio.io" "web"] (virtualservice "v1beta1")
                         ["virtualservice.networking.istio.io" "web"] (virtualservice "v1")}))]
    (is (true? result) printed)
    (is (str/includes? printed "no differences") printed)
    (is (not (str/includes? printed "apiVersion")) printed)))

(def ^:private widget-manifest
  "---\napiVersion: example.com/v1beta1\nkind: Widget\nmetadata:\n  name: w\nspec:\n  size: 1\n")

(deftest drift-keeps-an-unserved-type-unchecked
  (let [{:keys [result printed]}
        (drift (cluster widget-manifest
                        {["widget.v1beta1.example.com" "w"] :unserved
                         ["widget.example.com" "w"] :unserved}))]
    (is (false? result))
    (is (str/includes? printed "Widget w: NOT compared - the cluster does not serve widget.example.com") printed)))

(deftest drift-reads-a-version-the-cluster-stopped-serving-at-the-preferred-one
  (let [{:keys [printed]}
        (drift (cluster virtualservice-manifest
                        {["virtualservice.v1beta1.networking.istio.io" "web"] :unserved
                         ["virtualservice.networking.istio.io" "web"] (virtualservice "v1")}))]
    (is (str/includes? printed "VirtualService web differs:") printed)
    (is (str/includes? printed "apiVersion: rendered \"networking.istio.io/v1beta1\", live \"networking.istio.io/v1\"") printed)))
