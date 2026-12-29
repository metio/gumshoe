;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.flux.uninstall
  "Uninstalls a Flux-managed Helm release for good - for a release that is
   being retired, where `flux/clear-helm-storage` would install it again.

   It suspends the Kustomization or ResourceSet that renders the
   HelmRelease, then the HelmRelease, and waits for a Helm action already
   running to end. It deletes the release's workloads before its volumes,
   including the claims its StatefulSets made from their
   volumeClaimTemplates, then runs helm uninstall and drops whatever is left
   of the Helm storage, confirming it is empty. The volumes are deleted with
   their data, so their step asks again.

   It never resumes the HelmRelease or its owner: both stay suspended, so
   Flux installs nothing again, and removing them from their source is the
   next step. Every deleting step refuses while the owner or the
   HelmRelease is not suspended, while a Helm action is running, and on any
   read that did not answer.

   It refuses, before it suspends anything, a release whose Helm storage and
   objects live in two namespaces, as a HelmRelease with a targetNamespace
   has them: helm uninstall takes one namespace for both and would leave
   objects behind. helm-controller uninstalls such a release when its
   HelmRelease is deleted while it is not suspended: remove it from its
   source where the owner prunes, or delete it once nothing renders it. Then
   check the release namespace for objects left behind and delete the claims
   made from volumeClaimTemplates by hand. With no Helm revision left,
   helm-controller deletes nothing, and the objects have to be found and
   deleted by hand."
  (:require [gumshoe.playbook :as playbook]
            [gumshoe.tools.flux-uninstall :as uninstall]))

(playbook/book
 (merge uninstall/playbook
        {:description "Uninstalls a Flux-managed Helm release for good and leaves its HelmRelease and owner suspended"}))
