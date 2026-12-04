;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.admission-refusals
  "Reads which admission control refused an API request from the error message
   kube-apiserver returned for it. Pure over the message text, so a detective
   that holds such a message (a namespace's deletion condition, a FailedCreate
   event) can name the webhook or policy without another read.

   The formats are kube-apiserver's own (k8s.io/apiserver 0.37):

   - a webhook that answers with allowed=false:
     `admission webhook \"<name>\" denied the request: <message>`, or
     `... denied the request without explanation` (webhook/errors/statuserror.go);
   - a ValidatingAdmissionPolicy binding with a Deny action:
     `ValidatingAdmissionPolicy '<policy>' with binding '<binding>' denied request: <message>`,
     or without the binding part (policy/validating/dispatcher.go), wrapped by
     admission.NewForbidden as `<resource> \"<name>\" is forbidden: ...`;
   - any admission policy (validating or mutating) that fails with
     failurePolicy Fail, which includes a policy or binding that cannot be
     configured: `policy '<policy>' with binding '<binding>' denied request: <message>`
     or `policy \"<policy>\" denied request: <message>` (policy/generic/policy_dispatcher.go);
   - a webhook kube-apiserver could not call:
     `failed calling webhook \"<name>\": <reason>`, wrapped as
     `Internal error occurred: ...` (util/webhook/error.go).

   The first three are decisions: the same request is refused again until
   somebody changes the webhook or the policy. The last is a backend failure,
   which ends on its own once the webhook answers."
  (:require [briko.text :as text]
            [clojure.string :as str]))

(def name-limit
  "The most columns of a webhook, policy or binding name a refusal keeps.
   Kubernetes names are at most 253 characters, so a longer one is not a name."
  253)

(def ^:private patterns
  "Each refusal format with the refusal it reads as and how to read its names
   from the regex groups."
  [{:pattern #"admission webhook \"([^\"]*)\" denied the request"
    :refusal :denied :by :webhook
    :names (fn [[_ webhook]] {:name webhook})}
   {:pattern #"ValidatingAdmissionPolicy '([^']*)'(?: with binding '([^']*)')? denied request"
    :refusal :denied :by :validating-admission-policy
    :names (fn [[_ policy binding]] {:name policy :binding binding})}
   {:pattern #"(?<![A-Za-z])policy (?:'([^']*)' with binding '([^']*)'|\"([^\"]*)\") denied request"
    :refusal :denied :by :admission-policy
    :names (fn [[_ policy binding bare]] {:name (or policy bare) :binding binding})}
   {:pattern #"failed calling webhook \"([^\"]*)\""
    :refusal :unreachable :by :webhook
    :names (fn [[_ webhook]] {:name webhook})}])

(defn- bounded
  "A name as a refusal carries it: nil when blank, cut to name-limit."
  [s]
  (when-not (str/blank? s)
    (text/cut s name-limit)))

(defn- matches
  "Every refusal the message holds, as [position refusal]."
  [message]
  (for [{:keys [pattern refusal by names]} patterns
        [position groups] (let [matcher (re-matcher pattern message)]
                            (loop [found []]
                              (if (.find matcher)
                                (recur (conj found [(.start matcher) (re-groups matcher)]))
                                found)))
        :let [{:keys [name binding]} (names groups)]]
    [position
     (cond-> {:refusal refusal :by by}
       (bounded name) (assoc :name (bounded name))
       (bounded binding) (assoc :binding (bounded binding)))]))

(defn refusal
  "The admission refusal an API error message reports, or nil when it reports
   none. A map of :refusal (:denied for a webhook or policy decision,
   :unreachable for a webhook kube-apiserver could not call), :by
   (:webhook, :validating-admission-policy or :admission-policy), and the
   :name and :binding the message names, each left out when absent. The message
   is made printable before it is read, so the names hold no control
   characters. A message aggregating several errors reports its first denial
   ahead of any unreachable webhook, because a denial is the one that does not
   end by itself."
  [message]
  (let [found (sort-by first (matches (text/printable (str message))))]
    (or (some (fn [[_ r]] (when (= :denied (:refusal r)) r)) found)
        (second (first found)))))

(defn describe
  "The refusing webhook or policy as a phrase, e.g. `admission webhook
   \"deny.example.com\"` or `ValidatingAdmissionPolicy 'guard' with binding
   'guard-binding'`."
  [{:keys [by name binding]}]
  (let [kind (case by
               :webhook "admission webhook"
               :validating-admission-policy "ValidatingAdmissionPolicy"
               :admission-policy "admission policy")]
    (str (if name
           (str kind " " (if (= :webhook by) (str "\"" name "\"") (str "'" name "'")))
           (str "an unnamed " kind))
         (when binding (str " with binding '" binding "'")))))
