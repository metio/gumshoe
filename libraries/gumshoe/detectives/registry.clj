;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.registry
  "The registry of detectives, grouped into scopes that compose: a book runs one
   scope, or the whole registry. It is a plugin seam - a plugin adds its own
   detectives to a scope (or a brand new scope) with `register!`, and because a
   detective book resolves its scope when it runs (after plugins load), those
   plugin detectives join the scan with no change to the core."
  (:require [gumshoe.apiversions :as apiversions]
            [gumshoe.capabilities :as capabilities]
            [gumshoe.detectives.apiversions :as apiversions-detectives]
            [gumshoe.detectives.autoscaler :as autoscaler]
            [gumshoe.detectives.capacity :as capacity]
            [gumshoe.detectives.controlplane :as controlplane]
            [gumshoe.detectives.csi :as csi]
            [gumshoe.detectives.csr :as csr]
            [gumshoe.detectives.custom-resources :as custom-resources]
            [gumshoe.detectives.disruption :as disruption]
            [gumshoe.detectives.duplicate-env :as duplicate-env]
            [gumshoe.detectives.events :as events]
            [gumshoe.detectives.evpn :as evpn]
            [gumshoe.detectives.expectations :as expectations]
            [gumshoe.detectives.gitops :as gitops]
            [gumshoe.detectives.helm :as helm]
            [gumshoe.detectives.ipfamily :as ipfamily]
            [gumshoe.detectives.mail :as mail]
            [gumshoe.detectives.network :as network]
            [gumshoe.detectives.nodes :as nodes]
            [gumshoe.detectives.namespaces :as namespaces]
            [gumshoe.detectives.pod-security :as pod-security]
            [gumshoe.detectives.pod-creation :as pod-creation]
            [gumshoe.detectives.pod-startup :as pod-startup]
            [gumshoe.detectives.pods :as pods]
            [gumshoe.detectives.posture :as posture]
            [gumshoe.detectives.quotas :as quotas]
            [gumshoe.detectives.rbac :as rbac]
            [gumshoe.detectives.references :as references]
            [gumshoe.detectives.services :as services]
            [gumshoe.detectives.snapshots :as snapshots]
            [gumshoe.detectives.storage :as storage]
            [gumshoe.detectives.template-drift :as template-drift]
            [gumshoe.detectives.terminating :as terminating]
            [gumshoe.detectives.tls-chain :as tls-chain]
            [gumshoe.detectives.tls-secrets :as tls-secrets]
            [gumshoe.detectives.upgrade :as upgrade]
            [gumshoe.detectives.workloads :as controllers]
            [gumshoe.json :as json]
            [gumshoe.kubectl :as kubectl]))

(defonce ^:private registry (atom {}))

(defn register!
  "Adds detectives to a scope, creating it if new. Built-ins register the core
   scopes below; a plugin registers into an existing scope (to enrich a scan) or
   a new one (to add its own)."
  [scope detectives]
  (swap! registry update scope (fnil into []) (vec detectives)))

(defn all
  "Every registered detective, de-duplicated by :name (in case a plugin and a
   built-in share a name)."
  []
  (reduce (fn [acc detective]
            (if (some #(= (:name %) (:name detective)) acc) acc (conj acc detective)))
          []
          (apply concat (vals @registry))))

(def opt-in-scopes
  "Scopes a whole-cluster scan leaves out. Posture findings describe choices
   that may be deliberate, and :exec holds checks that run a command inside a
   pod, which needs create on pods/exec - a write-level grant a reader of the
   resource API does not hold and should not be asked for. :proxy holds
   checks that GET a pod's own HTTP API through the API server's pod proxy,
   which needs get on pods/proxy - a grant that reaches into workloads, and
   one a scan without it would report as unread on every run. :mail, :fabric
   and :tls-chain judge evidence their own books collect with dig, openssl
   and ssh; a cluster scan has no collector for it and would read each key
   as a resource type, so a CRD that happens to resolve as \"domain\" or
   \"probes\" would become the mail domain. All of them run only when a
   book asks for them by name."
  #{:posture :exec :proxy :mail :fabric :tls-chain})

(defn for-scope
  "The detectives in a scope; :all spans every scope but the opt-in ones.
   Resolved when a book runs, so plugin-registered detectives are included."
  [scope]
  (if (= scope :all)
    (let [opt-in (set (map :name (mapcat #(get @registry %) opt-in-scopes)))]
      (vec (remove #(opt-in (:name %)) (all))))
    (vec (get @registry scope []))))

(defn with-capabilities
  "detectives, each taking the :capabilities its registered namesake carries
   when it names none itself. A book that lists a package's detectives directly
   holds the untagged vector; the registry holds the tagged one."
  [detectives]
  (let [by-name (into {} (keep #(when (:capabilities %) [(:name %) (:capabilities %)])) (all))]
    (mapv #(if-let [caps (and (not (contains? % :capabilities)) (by-name (:name %)))]
             (assoc % :capabilities caps)
             %)
          detectives)))

;; --- evidence collectors ----------------------------------------------------

(defn- get-all-collector
  "The default collector: read every object of a resource type. Used for any
   evidence key with no collector of its own, i.e. every plain resource type."
  [context type]
  (kubectl/get-all context type))

(defonce ^:private collectors (atom {}))

(defn register-collector!
  "Registers how the evidence for a key is fetched. collect-evidence! resolves a
   collector for each :requires key and calls (collector context key); the plain
   resource reads and a custom read (e.g. one backed by `kubectl api-resources`)
   go through the same seam, so a detective needing custom evidence composes into
   a shared scan. A collector takes [context key] - a custom one that ignores the
   key is fine."
  [key collector]
  (swap! collectors assoc key collector))

(defn collector-for
  "The collector for an evidence key: its registered one, or the get-all default."
  [key]
  (get @collectors key get-all-collector))

;; --- the built-in scopes ---------------------------------------------------

(defn capability-answers
  "The capability detectors' answers for the scan's context, or nil when the
   scan inspects another one: the detectors take no context and probe the
   current kubectl context, so their answers say nothing about any other."
  [context current-context]
  (when (= context current-context)
    (capabilities/detect-answers)))

(register-collector! "capabilities"
                     (fn [context _key] (capability-answers context (kubectl/current-context))))
(register! :platform (concat controlplane/detectives nodes/detectives csi/detectives expectations/detectives
                             ipfamily/detectives apiversions-detectives/detectives
                             namespaces/detectives references/platform-detectives custom-resources/detectives))
;; the api-version-drift detective reads `kubectl api-resources` (not a get), so
;; it registers that collector for every scan it joins. The collector takes
;; [context key]; the key is fixed here, so it is ignored.
(register-collector! "api-resources" (fn [context _key] (apiversions/advertised-versions context)))
;; Calico's v3 policy types are served only where Calico runs. Their reads
;; answer with an empty list on a cluster whose discovery confirms it does not
;; serve them and stay nil when they or that discovery fail, so the network
;; checks can join them.
(doseq [type network/calico-policy-types]
  (register-collector! type (fn [context key] (kubectl/get-all-optional context key))))
;; Secrets are read by name only, so no detective holds what they contain.
(register-collector! "secret-names" (fn [context _key] (kubectl/secret-names context)))
(defn covered-types
  "The plural.group types some registered detective reads already, so the
   generic condition fallback leaves them to it."
  []
  (into #{} (filter #(and (string? %) (re-find #"\." %))) (mapcat :requires (all))))

;; The covered types are computed when a scan collects, so a tool package a
;; casebook registers keeps its own types.
(register-collector! "custom-resources" (fn [context _key] (kubectl/custom-resources context (covered-types))))
(register-collector! "deprecated-api-requests"
                     (fn [context _key] (some-> (kubectl/raw-text context "/metrics") posture/parse-deprecated-requests)))
;; TLS Secrets are read with their certificate only, never their private key.
(register-collector! "tls-secrets" (fn [context _key] (kubectl/tls-secrets context)))
;; Helm releases are read from their Secrets' labels, never the release payload.
(register-collector! "helm-releases" (fn [context _key] (kubectl/helm-releases context)))
(register! :workloads (concat controllers/detectives helm/detectives pods/detectives pod-creation/detectives pod-startup/detectives
                              services/detectives storage/detectives terminating/detectives
                              references/detectives tls-secrets/detectives
                              disruption/detectives quotas/detectives capacity/detectives duplicate-env/detectives
                              snapshots/detectives))
(register! :signals events/detectives)
(register! :security (concat rbac/detectives references/security-detectives pod-security/detectives
                             network/detectives))
(register! :mail mail/detectives)
(register! :tls-chain tls-chain/detectives)
;; The API server's /version document, for the skew checks.
(register-collector! "server-version"
                     (fn [context _key] (json/parse-strict (kubectl/raw-text context "/version") json/kubectl-output)))
(register! :platform upgrade/detectives)
;; The autoscaler's status ConfigMap, read by name; nil when no autoscaler runs.
(register-collector! "cluster-autoscaler-status"
                     (fn [context _key]
                       (kubectl/get-namespaced-resource context "kube-system" "configmaps" "cluster-autoscaler-status")))
;; The same ConfigMap's status parsed, nil when it is in a format the check
;; does not read, so the check counts as unread there instead of passed.
(register-collector! autoscaler/parsed-status-key
                     (fn [context _key]
                       (autoscaler/parse-status
                        (kubectl/get-namespaced-resource context "kube-system" "configmaps" "cluster-autoscaler-status"))))
(register! :platform autoscaler/detectives)
(register! :platform csr/detectives)
;; The :upgrade scope gathers what decides whether the next upgrade goes
;; through: what the new version removes, what an upgrade recreates and drains,
;; and which nodes it would leave outside the skew policy.
(def upgrade-checks
  #{"deprecated-api-requests" "deprecated-stored-versions" "version-drift" "api-services" "crd-health"
    "webhook-references" "webhook-backends" "kubelet-skew" "kubelet-apiserver-skew" "pdbs" "node-removals"
    "control-plane"})
(register! :upgrade (filter #(upgrade-checks (:name %))
                            (concat posture/detectives apiversions-detectives/detectives custom-resources/detectives
                                    references/platform-detectives upgrade/detectives nodes/detectives
                                    disruption/detectives controlplane/detectives)))
(register! :posture (concat posture/detectives template-drift/detectives gitops/detectives))
;; the fabric detectives read evidence collected over ssh, so they contribute
;; nothing to a kubectl-only scan and simply stay silent there.
(register! :fabric evpn/detectives)
