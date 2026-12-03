;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.detectives.helm
  "Detective for releases installed with the helm CLI: a latest revision that
   failed, one stuck pending, which makes helm refuse every further install,
   upgrade and rollback of the release, and one stuck uninstalling. Each
   release is judged by its newest revision; older ones are history."
  (:require [clojure.string :as str]
            [gumshoe.kubectl :as kubectl]
            [gumshoe.onset :as onset]))

(def ^:private stuck-minutes
  "How long an operation may hold a release before it counts as stuck rather
   than running - longer than helm's default --timeout of five minutes."
  10)

(defn- epoch-instant
  "The Instant of a unix-seconds label value, or nil when it is absent or out
   of range."
  [seconds]
  (when (integer? seconds)
    (try (java.time.Instant/ofEpochSecond seconds)
         (catch java.time.DateTimeException _ nil))))

(defn changed-at
  "When a revision last changed: the newest of Helm's modifiedAt and createdAt
   labels (both unix seconds) and the Secret's metadata.creationTimestamp, or
   nil when none of them can be read.

   The newest counts, because each can lag behind the others: the labels come
   from the helm client's clock and from whatever wrote the revision last,
   while the API server stamps creationTimestamp when the Secret is created. A
   stale label must not age a revision the API server created minutes ago,
   which would report a running operation as stuck.

   With now, a reading more than stuck-minutes after now is ignored: a label
   from a broken clock would otherwise keep a stuck release looking fresh. An
   unreadable value counts as absent, so it can neither throw nor make a
   revision look fresh; a revision with no readable value has nil, which
   release-finding treats as stuck."
  ([revision]
   (changed-at revision nil))
  ([{:keys [modified-at created-at creation-timestamp]} ^java.time.Instant now]
   (let [latest-plausible (some-> now (.plus (java.time.Duration/ofMinutes stuck-minutes)))
         readings (cond->> (keep identity [(epoch-instant modified-at)
                                           (epoch-instant created-at)
                                           (onset/instant creation-timestamp)])
                    latest-plausible (remove #(.isAfter ^java.time.Instant % latest-plausible)))]
     (when (seq readings)
       (reduce (fn [^java.time.Instant a ^java.time.Instant b] (if (.isAfter b a) b a)) readings)))))

(defn- minutes-since
  [revision now]
  (when now
    (when-let [at (changed-at revision now)]
      (.toMinutes (java.time.Duration/between at ^java.time.Instant now)))))

(defn latest-revisions
  "The newest revision of every release, keyed by [namespace release], with the
   revisions of that release that are still deployed."
  [revisions]
  (for [[_ history] (group-by (juxt :namespace :release) revisions)
        :let [ordered (sort-by #(or (:version %) 0) history)]]
    (assoc (last ordered)
           :deployed (keep #(when (= "deployed" (:status %)) (:version %)) (butlast ordered)))))

(defn- secret-name
  [{:keys [release version]}]
  (format "sh.helm.release.v1.%s.v%s" release version))

(defn release-finding
  [{:keys [namespace release status version deployed] :as revision} now]
  (let [minutes (minutes-since revision now)
        base {:component (str namespace "/" release)}
        stuck? (or (nil? minutes) (>= minutes stuck-minutes))
        last-good (last deployed)]
    (some->
     (cond
       (str/starts-with? status "pending-")
       (when stuck?
         (assoc base :severity :critical
                :summary (format "Helm release is stuck in %s (revision %s)" status version)
                :hint (str "helm refuses every install, upgrade and rollback of it with \"another operation (install/upgrade/rollback) is in progress\" - "
                           "once no helm process works on it, "
                           (if last-good
                             (format "helm rollback %s %d -n %s" release last-good namespace)
                             (format "helm uninstall %s -n %s" release namespace))
                           " or delete Secret " (secret-name revision) " frees it")))

       (= "failed" status)
       (assoc base :severity (if last-good :warning :critical)
              :summary (format "Helm release's last operation failed (revision %s)" version)
              :hint (if last-good
                      (format "revision %d is still deployed - helm history %s -n %s shows what failed" last-good release namespace)
                      (format "no revision of it is deployed - helm history %s -n %s shows what failed" release namespace)))

       (= "uninstalling" status)
       (when stuck?
         (assoc base :severity :warning
                :summary (format "Helm release is stuck uninstalling (revision %s)" version)
                :hint "a resource it deletes is held by a finalizer, or the helm process died - helm uninstall again once the resources are gone"))

       :else nil)
     (onset/since (some-> (changed-at revision now) str)))))

(defn detect-helm-releases
  [evidence]
  (keep #(release-finding % (:now evidence))
        (latest-revisions (kubectl/items-of (get evidence "helm-releases")))))

(def detectives
  [{:name "helm-releases"
    :description "Helm releases whose latest revision failed or is stuck pending or uninstalling"
    :requires ["helm-releases"]
    :detect detect-helm-releases}])
