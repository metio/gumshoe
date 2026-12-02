;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.gateway-test
  (:require [clojure.test :refer [deftest is testing]]
            [gumshoe.capabilities :as capabilities]
            [gumshoe.detective :as detective]
            [gumshoe.detectives.gateway :as gateway]
            [gumshoe.detectives.registry :as registry]
            [gumshoe.tools.gateway]))

(defn- summaries [findings] (set (map :summary findings)))

(deftest gateway-detective-test
  (let [evidence {gateway/gateway-type
                  {:items [{:metadata {:namespace "traffic" :name "main"}
                            :status {:conditions [{:type "Accepted" :status "True"}
                                                  {:type "Programmed" :status "False"
                                                   :reason "AddressNotAssigned"}]
                                     :listeners [{:name "https"
                                                  :attachedRoutes 3
                                                  :conditions [{:type "ResolvedRefs" :status "False"
                                                                :reason "InvalidCertificateRef"}]}
                                                 {:name "unused"
                                                  :attachedRoutes 0
                                                  :conditions [{:type "Accepted" :status "True"}]}]}}]}}
        findings (gateway/detect-gateway-problems evidence)]
    (is (= #{"Gateway is not Programmed (AddressNotAssigned)"
             "listener https is not ResolvedRefs (InvalidCertificateRef)"
             "listener unused has no attached routes"}
           (summaries findings)))))

(deftest httproute-detective-test
  (let [evidence {gateway/httproute-type
                  {:items [{:metadata {:namespace "moodle" :name "web"}
                            :spec {:parentRefs [{:name "main"}]}
                            :status {:parents [{:parentRef {:group "gateway.networking.k8s.io" :kind "Gateway" :name "main"}
                                                :conditions [{:type "Accepted" :status "False"
                                                              :reason "NoMatchingListenerHostname"}]}]}}
                           {:metadata {:namespace "orphan" :name "lost"}
                            :spec {:parentRefs [{:name "main"}]}
                            :status {:parents []}}
                           {:metadata {:namespace "fine" :name "ok"}
                            :spec {:parentRefs [{:name "main"}]}
                            :status {:parents [{:parentRef {:name "main"}
                                                :conditions [{:type "Accepted" :status "True"}]}]}}]}}
        findings (gateway/detect-httproute-problems evidence)]
    (is (= #{"HTTPRoute is not Accepted by main (NoMatchingListenerHostname)"
             "HTTPRoute is not accepted by any Gateway or ListenerSet"}
           (summaries findings)))))

(defn- listenerset-ref [section]
  {:group "gateway.networking.k8s.io" :kind "ListenerSet" :name "hedgedoc" :sectionName section})

(defn- route-parent [section accepted? reason]
  {:parentRef (listenerset-ref section)
   :conditions [{:type "Accepted" :status (if accepted? "True" "False") :reason reason}
                {:type "ResolvedRefs" :status "True" :reason "ResolvedRefs"}]})

(defn- hedgedoc-route
  "HTTPRoute/hedgedoc as read on kube.bastelgenosse.de on 2026-12-02 (request
   22ee2eda): the spec declares hedgedoc/https, and status still carries the
   https-0 entry of a spec that has since dropped it."
  [declared parents]
  {:metadata {:namespace "bastelgenosse-hedgedoc-migration-oidc" :name "hedgedoc"}
   :spec {:parentRefs (mapv (fn [section] {:group "gateway.networking.k8s.io" :kind "ListenerSet"
                                           :name "hedgedoc" :sectionName section})
                            declared)}
   :status {:parents parents}})

(defn- route-findings [& routes]
  (gateway/detect-httproute-problems {gateway/httproute-type {:items (vec routes)}}))

(deftest a-route-is-judged-by-the-parents-its-spec-declares
  (testing "a stale entry for a dropped parentRef raises no finding while the declared parent accepts"
    (is (empty? (route-findings
                 (hedgedoc-route ["https"] [(route-parent "https-0" false "NoMatchingParent")
                                            (route-parent "https" true "Accepted")])))))
  (testing "a stale entry alone, with no entry for the declared parent, reads as accepted by nobody"
    (is (= [[:warning "HTTPRoute is not accepted by any Gateway or ListenerSet"]]
           (map (juxt :severity :summary)
                (route-findings (hedgedoc-route ["https"] [(route-parent "https-0" false "NoMatchingParent")]))))))
  (testing "a route every declared parent accepts is clean"
    (is (empty? (route-findings (hedgedoc-route ["https" "http"] [(route-parent "https" true "Accepted")
                                                                   (route-parent "http" true "Accepted")])))))
  (testing "a declared parent that refuses still reports, naming that parent, beside the stale entry"
    (is (= [[:critical "HTTPRoute is not Accepted by hedgedoc/https (NoMatchingParent)"]]
           (map (juxt :severity :summary)
                (route-findings (hedgedoc-route ["https"] [(route-parent "https-0" false "NoMatchingParent")
                                                           (route-parent "https" false "NoMatchingParent")]))))))
  (testing "one refused parent of several declared ones reports, though the other accepts"
    (is (= [[:critical "HTTPRoute is not Accepted by hedgedoc/http (NotAllowedByListeners)"]]
           (map (juxt :severity :summary)
                (route-findings (hedgedoc-route ["https" "http"] [(route-parent "https" true "Accepted")
                                                                   (route-parent "http" false "NotAllowedByListeners")])))))))

(deftest declared-parents-fills-in-the-defaults-of-a-parent-ref
  (let [route (fn [spec-ref status-ref]
                {:metadata {:namespace "shop" :name "web"}
                 :spec {:parentRefs [spec-ref]}
                 :status {:parents [{:parentRef status-ref :conditions []}]}})]
    (is (= 1 (count (gateway/declared-parents
                     (route {:name "main"}
                            {:group "gateway.networking.k8s.io" :kind "Gateway" :namespace "shop" :name "main"})))))
    (testing "another namespace, section, port or kind is another parent"
      (is (empty? (gateway/declared-parents (route {:name "main"} {:name "main" :namespace "traffic"}))))
      (is (empty? (gateway/declared-parents (route {:name "main" :sectionName "https"} {:name "main" :sectionName "http"}))))
      (is (empty? (gateway/declared-parents (route {:name "main" :port 443} {:name "main"}))))
      (is (empty? (gateway/declared-parents (route {:kind "ListenerSet" :name "main"} {:name "main"})))))
    (testing "the core group is the empty string and does not take the default"
      (is (empty? (gateway/declared-parents (route {:group "" :kind "Service" :name "main"}
                                                   {:kind "Service" :name "main"})))))))

(deftest a-route-missing-its-listener-set-section-names-the-rename-book
  (let [finding (fn [parent-ref reason]
                  (first (gateway/detect-httproute-problems
                          {gateway/httproute-type
                           {:items [{:metadata {:namespace "shop" :name "web"}
                                     :spec {:parentRefs [parent-ref]}
                                     :status {:parents [{:parentRef parent-ref
                                                         :conditions [{:type "Accepted" :status "False"
                                                                       :reason reason :message "no matching parent"}]}]}}]}})))]
    (is (= "no matching parent - no listener of ListenerSet web is named https; tools/gateway/runbooks/rename_listeners.clj renames a numbered listener to it"
           (:hint (finding {:kind "ListenerSet" :name "web" :sectionName "https"} "NoMatchingParent"))))
    (is (re-find #"rename_listeners" (:hint (finding {:kind "XListenerSet" :name "web" :sectionName "https"} "NoMatchingParent"))))
    (testing "a Gateway parent, a route without a section and another reason keep the controller's message"
      (is (= "no matching parent" (:hint (finding {:name "main" :sectionName "https"} "NoMatchingParent"))))
      (is (= "no matching parent" (:hint (finding {:kind "ListenerSet" :name "web"} "NoMatchingParent"))))
      (is (= "no matching parent" (:hint (finding {:kind "ListenerSet" :name "web" :sectionName "https"} "NotAllowedByListeners")))))))

(deftest dummy-listener-skipped-test
  (testing "the mandatory dummy listener (zero routes by design) is not reported, others still are"
    (let [evidence {gateway/gateway-type
                    {:items [{:metadata {:namespace "traffic" :name "main"}
                              :status {:conditions [{:type "Accepted" :status "True"}
                                                    {:type "Programmed" :status "True"}]
                                       :listeners [{:name "dummy" :attachedRoutes 0
                                                    :conditions [{:type "Accepted" :status "True"}]}
                                                   {:name "real" :attachedRoutes 0
                                                    :conditions [{:type "Accepted" :status "True"}]}]}}]}}
          findings (gateway/detect-gateway-problems evidence)]
      (is (= #{"listener real has no attached routes"} (summaries findings)))))
  (testing "the dummy listener name is configurable through env.edn"
    (let [evidence {"config" {:gateway {:dummy-listener "placeholder"}}
                    gateway/gateway-type
                    {:items [{:metadata {:namespace "traffic" :name "main"}
                              :status {:listeners [{:name "placeholder" :attachedRoutes 0}]}}]}}]
      (is (empty? (gateway/detect-gateway-problems evidence))))))

(deftest listenerset-detective-test
  (let [gateways {:items [{:metadata {:namespace "traffic" :name "main"}
                           :status {:conditions [{:type "Accepted" :status "True"}]}}]}
        listenersets {:items [{:metadata {:namespace "moodle" :name "refused"}
                               :spec {:parentRef {:namespace "traffic" :name "main"}}
                               :status {:conditions [{:type "Accepted" :status "False"
                                                      :reason "NotAllowed"}]}}
                              {:metadata {:namespace "moodle" :name "dangling"}
                               :spec {:parentRef {:namespace "traffic" :name "gone"}}
                               :status {:conditions [{:type "Accepted" :status "True"}]}}
                              {:metadata {:namespace "moodle" :name "healthy"}
                               :spec {:parentRef {:namespace "traffic" :name "main"}}
                               :status {:conditions [{:type "Accepted" :status "True"}
                                                     {:type "Programmed" :status "True"}]}}]}
        evidence {gateway/gateway-type gateways
                  "xlistenersets.gateway.networking.x-k8s.io" listenersets}
        findings (gateway/detect-listenerset-problems evidence)]
    (testing "a ListenerSet the Gateway refused (Accepted=False) is reported - not in the allowed set"
      (is (contains? (summaries findings) "ListenerSet is not Accepted (NotAllowed)")))
    (testing "a ListenerSet whose parent Gateway does not exist is reported"
      (is (contains? (summaries findings)
                     "ListenerSet points at Gateway traffic/gone which does not exist")))
    (testing "a healthy ListenerSet attached to a real Gateway is silent"
      (is (= 2 (count findings))))))

(deftest package-registers-traffic-scope-and-capability-test
  (is (seq (registry/for-scope :traffic)) "the package fills the :traffic scan scope")
  (is (contains? (set (capabilities/registered)) :gateway-api)))

(defn- listenersets-check []
  (first (filter #(= "listenersets" (:name %)) gateway/detectives)))

(deftest the-listenerset-check-is-unread-when-neither-listenerset-read-answered
  (let [evidence {gateway/gateway-type {:items []}}]
    (is (true? (detective/unread? (listenersets-check) evidence)))
    (is (empty? (gateway/detect-listenerset-problems evidence))))
  (testing "either ListenerSet read answering is enough, an empty one too"
    (doseq [type gateway/listenerset-types]
      (is (false? (detective/unread? (listenersets-check)
                                     {gateway/gateway-type {:items []} type {:items []}}))
          type))))

(deftest a-listenerset-is-judged-only-when-its-reads-answered
  (let [dangling {:items [{:metadata {:namespace "moodle" :name "dangling"}
                           :spec {:parentRef {:namespace "traffic" :name "gone"}}}]}]
    (is (= 1 (count (gateway/detect-listenerset-problems
                     {gateway/gateway-type {:items []}
                      "listenersets.gateway.networking.k8s.io" dangling}))))
    (is (empty? (gateway/detect-listenerset-problems
                 {"listenersets.gateway.networking.k8s.io" dangling}))
        "without the Gateway read every parent would read as missing")))
