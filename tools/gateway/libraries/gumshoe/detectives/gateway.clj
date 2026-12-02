;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.gateway
  "Detectives for the Gateway API: Gateways and their listeners, the ListenerSets
   that attach to them, and the HTTPRoutes that route through both.

   Routing here is indirect: an HTTPRoute attaches to a ListenerSet, the
   ListenerSet attaches to a Gateway, and the Gateway decides which ListenerSets
   it allows. A ListenerSet whose Accepted condition is False is one the Gateway
   refused - it is not in the allowed set - which the controller reports for us,
   so there is no need to reimplement the allow rules here.

   Every Gateway carries one mandatory dummy listener (a Gateway with no
   listeners is rejected); real traffic flows through ListenerSets, so that dummy
   listener legitimately has zero attached routes and is skipped rather than
   reported. Its name defaults to \"dummy\" and can be set with
   [:gateway :dummy-listener] in env.edn."
  (:require [gumshoe.evidence :as evidence]
            [gumshoe.kubectl :as kubectl]))

(def gateway-type "gateways.gateway.networking.k8s.io")
(def httproute-type "httproutes.gateway.networking.k8s.io")

(def listenerset-types
  "The ListenerSet resource under both the experimental and graduated API group
   names - whichever the cluster serves yields evidence, the other is empty."
  ["xlistenersets.gateway.networking.x-k8s.io"
   "listenersets.gateway.networking.k8s.io"])

(defn- listenersets
  [evidence]
  (mapcat #(kubectl/items-of (get evidence %)) listenerset-types))

(defn- dummy-listener-name
  [evidence]
  (get-in evidence ["config" :gateway :dummy-listener] "dummy"))

(defn- false-conditions
  "The conditions of the given types that are explicitly False."
  [conditions types]
  (filter #(and (contains? types (:type %)) (= "False" (:status %))) conditions))

(defn detect-gateway-problems
  [evidence]
  (let [gateways (kubectl/items-of (get evidence gateway-type))
        dummy (dummy-listener-name evidence)]
    (concat
     (for [gateway gateways
           condition (false-conditions (-> gateway :status :conditions)
                                       #{"Accepted" "Programmed"})]
       {:severity :critical
        :component (kubectl/namespace-name-of gateway)
        :summary (format "Gateway is not %s (%s)" (:type condition) (or (:reason condition) "unknown"))
        :hint (:message condition)})
     (for [gateway gateways
           listener (-> gateway :status :listeners)
           condition (false-conditions (:conditions listener)
                                       #{"Accepted" "Programmed" "ResolvedRefs"})]
       {:severity :critical
        :component (kubectl/namespace-name-of gateway)
        :summary (format "listener %s is not %s (%s)"
                         (:name listener) (:type condition) (or (:reason condition) "unknown"))
        :hint (:message condition)})
     ;; the mandatory dummy listener has zero routes by design - real traffic
     ;; attaches to ListenerSets - so it is skipped here rather than reported.
     (for [gateway gateways
           listener (-> gateway :status :listeners)
           :when (not= dummy (:name listener))
           :when (= 0 (:attachedRoutes listener))]
       {:severity :info
        :component (kubectl/namespace-name-of gateway)
        :summary (format "listener %s has no attached routes" (:name listener))
        :hint "either it is brand new, or the routes and ListenerSets meant to attach here fail to"}))))

(defn- gateway-index
  "Gateways keyed by [namespace name], to resolve a ListenerSet's parentRef."
  [evidence]
  (into {} (for [gateway (kubectl/items-of (get evidence gateway-type))]
             [[(kubectl/namespace-of gateway) (kubectl/name-of gateway)] gateway])))

(def listenerset-joins
  "The read the ListenerSet check joins beside the ListenerSets themselves: a
   ListenerSet names its parent Gateway, and without the Gateway list every
   parent would read as missing. The two ListenerSet types are alternatives,
   one of them unserved, so neither is joined; they are consulted instead,
   and the check judges nothing when neither answered."
  [gateway-type])

(defn detect-listenerset-problems
  "ListenerSets the Gateway refused, with a listener that failed, or whose
   parent Gateway does not exist. Nothing is judged when the Gateway read did
   not answer, or when neither ListenerSet read did."
  [evidence]
  (let [sets (when (and (evidence/joined? evidence listenerset-joins)
                        (evidence/consulted? evidence listenerset-types))
               (listenersets evidence))
        gateways (gateway-index evidence)]
    (concat
     ;; A ListenerSet the Gateway refused reports Accepted=False (reason
     ;; NotAllowed) - that is precisely "not in the Gateway's allowed set",
     ;; already decided by the controller.
     (for [ls sets
           condition (false-conditions (-> ls :status :conditions)
                                       #{"Accepted" "Programmed"})]
       {:severity :critical
        :component (kubectl/namespace-name-of ls)
        :summary (format "ListenerSet is not %s (%s)"
                         (:type condition) (or (:reason condition) "unknown"))
        :hint (or (:message condition)
                  "the parent Gateway does not allow this ListenerSet")})
     (for [ls sets
           listener (-> ls :status :listeners)
           condition (false-conditions (:conditions listener)
                                       #{"Accepted" "Programmed" "ResolvedRefs"})]
       {:severity :critical
        :component (kubectl/namespace-name-of ls)
        :summary (format "ListenerSet listener %s is not %s (%s)"
                         (:name listener) (:type condition) (or (:reason condition) "unknown"))
        :hint (:message condition)})
     ;; the parentRef must resolve to a real Gateway, or the ListenerSet - and
     ;; every route through it - attaches to nothing.
     (for [ls sets
           :let [parent (-> ls :spec :parentRef)
                 parent-namespace (or (:namespace parent) (kubectl/namespace-of ls))
                 parent-name (:name parent)]
           :when parent-name
           :when (nil? (get gateways [parent-namespace parent-name]))]
       {:severity :critical
        :component (kubectl/namespace-name-of ls)
        :summary (format "ListenerSet points at Gateway %s/%s which does not exist"
                         parent-namespace parent-name)
        :hint "the parentRef is dangling - the ListenerSet attaches to nothing and its routes serve no traffic"}))))

(def ^:private listenerset-kinds #{"ListenerSet" "XListenerSet"})

(def rename-listeners-book
  "The book that renames a ListenerSet's listeners to the sections its routes
   attach to."
  "tools/gateway/runbooks/rename_listeners.clj")

(defn- route-hint
  "The condition's message, and for a ListenerSet parent without the section
   the route names, the book that renames its listeners."
  [parent condition]
  (let [parent-ref (:parentRef parent)]
    (if (and (= "NoMatchingParent" (:reason condition))
             (contains? listenerset-kinds (:kind parent-ref))
             (:sectionName parent-ref))
      (str (when-let [m (:message condition)] (str m " - "))
           (format "no listener of %s %s is named %s; %s renames a numbered listener to it"
                   (:kind parent-ref) (:name parent-ref) (:sectionName parent-ref) rename-listeners-book))
      (:message condition))))

(def ^:private parent-ref-defaults
  "The values a ParentReference takes for a field it leaves out."
  {:group "gateway.networking.k8s.io" :kind "Gateway"})

(defn- parent-ref-key
  "A parentRef of a route in route-namespace with its defaults filled in, so a
   ref the spec writes short and the ref the controller echoes in status
   compare equal. The core group is the empty string, which a ref may name,
   so only an absent group takes the default."
  [route-namespace parent-ref]
  {:group (if (some? (:group parent-ref)) (:group parent-ref) (:group parent-ref-defaults))
   :kind (or (:kind parent-ref) (:kind parent-ref-defaults))
   :namespace (or (:namespace parent-ref) route-namespace)
   :name (:name parent-ref)
   :sectionName (:sectionName parent-ref)
   :port (:port parent-ref)})

(defn declared-parents
  "The status.parents entries of route whose parentRef its spec.parentRefs
   still declares. The controller keeps a status entry for a parentRef the
   spec has dropped and leaves it Accepted=False for good, so an entry outside
   this set says nothing about how the route serves now."
  [route]
  (let [route-namespace (kubectl/namespace-of route)
        declared (into #{} (map #(parent-ref-key route-namespace %))
                       (-> route :spec :parentRefs))]
    (filter #(contains? declared (parent-ref-key route-namespace (:parentRef %)))
            (-> route :status :parents))))

(defn- parent-label
  [parent-ref]
  (cond-> (str (:name parent-ref))
    (:sectionName parent-ref) (str "/" (:sectionName parent-ref))))

(defn detect-httproute-problems
  "A finding for every condition a declared parent refuses, and a warning for a
   route no declared parent reports on. Every declared parent counts: a host
   routed through two parents loses half its traffic when one refuses it."
  [evidence]
  (let [routes (kubectl/items-of (get evidence httproute-type))]
    (concat
     (for [route routes
           parent (declared-parents route)
           condition (false-conditions (:conditions parent)
                                       #{"Accepted" "ResolvedRefs"})]
       {:severity :critical
        :component (kubectl/namespace-name-of route)
        :summary (format "HTTPRoute is not %s by %s (%s)"
                         (:type condition)
                         (parent-label (:parentRef parent))
                         (or (:reason condition) "unknown"))
        :hint (route-hint parent condition)})
     (for [route routes
           :when (empty? (declared-parents route))]
       {:severity :warning
        :component (kubectl/namespace-name-of route)
        :summary "HTTPRoute is not accepted by any Gateway or ListenerSet"
        :hint "no parentRef its spec declares reports on it - the route serves no traffic"}))))

(def detectives
  [{:name "gateways"
    :description "Gateways and listeners that are not accepted, programmed, or resolved"
    :requires [gateway-type]
    :detect detect-gateway-problems}
   {:name "listenersets"
    :description "ListenerSets the Gateway refused or that point at a missing Gateway"
    :requires (into listenerset-joins listenerset-types)
    :joins listenerset-joins
    :consults listenerset-types
    :detect detect-listenerset-problems}
   {:name "httproutes"
    :description "HTTPRoutes a parent their spec declares does not accept"
    :requires [httproute-type]
    :detect detect-httproute-problems}])
