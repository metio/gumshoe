;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns runbooks.detectives.tls-chain
  "Reads the TLS chain each endpoint serves with openssl s_client and judges
   it: CA keys on ECDSA P-256 (Chrome stops trusting them on 2027-03-15),
   the server's own key on P-256, a key exchange without X25519MLKEM768,
   and certificates that expired or expire soon."
  (:require [gumshoe.detective :as detective]
            [gumshoe.detectives.tls-chain :as tls-detectives]
            [gumshoe.inputs :as inputs]
            [gumshoe.tls-chain :as tls-chain]))

(def options
  (merge {:endpoints {:desc "An endpoint to read, host, host:port or [v6]:port (port 443 when omitted), repeatable"
                      :alias :e
                      :default (inputs/env-default [:tls :endpoints])
                      :coerce [:string]}
          :expiry-days {:desc "Report a certificate that expires within this many days"
                        :alias :w
                        :default tls-detectives/default-expiry-days
                        :coerce :long}}
         detective/output-option))

(def prerequisites
  {:installed-tools ["openssl"]})

(detective/book
 {:description "Reads the TLS chain each endpoint serves: CA keys on ECDSA P-256 (Chrome distrust 2027-03-15), post-quantum key exchange, expiry"
  :options options
  :prerequisites prerequisites
  :detectives tls-detectives/detectives
  :when-to-run "Reach for this before 2027-03-15 to find sites whose chain runs through a CA key on ECDSA P-256, which Chrome stops trusting then - and to see each site's key exchange, keys and expiry."
  :collect (fn [opts] (tls-chain/collect-evidence! (select-keys opts [:endpoints])))
  :extra (fn [evidence] {:endpoints (tls-chain/rows (get evidence "endpoints"))})})
