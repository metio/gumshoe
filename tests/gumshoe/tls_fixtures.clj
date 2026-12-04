;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.tls-fixtures
  "Throwaway certificates for tests, made with openssl in a temporary
   directory, and a TLS server on the loopback interface of this process
   that serves a chain of them. Nothing here reaches beyond 127.0.0.1."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str])
  (:import (java.io FileInputStream)
           (java.net InetAddress ServerSocket Socket)
           (java.security KeyStore)
           (javax.net.ssl KeyManagerFactory SSLContext SSLSocket)))

(def ^:private password "throwaway")

(defn- openssl!
  [dir & args]
  (let [r (process/sh (into ["openssl"] args) {:dir (str dir)})]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "openssl failed: " (:err r)) {:args args :result r})))
    r))

(defn- key-args
  [[kind param]]
  (case kind
    :ec ["-newkey" "ec" "-pkeyopt" (str "ec_paramgen_curve:" param)]
    :rsa ["-newkey" (str "rsa:" param)]
    :ed25519 ["-newkey" "ed25519"]))

(defn- serial []
  (str "0x" (format "%016x" (bit-and Long/MAX_VALUE (.nextLong (java.security.SecureRandom.))))))

(defn root!
  "A self-signed CA name with a key of key-spec ([:ec \"P-384\"], [:rsa 2048],
   [:ed25519]) in dir. Its extensions come from a file of its own rather
   than from the system's openssl.cnf, whose defaults differ between
   OpenSSL builds."
  [dir name key-spec]
  (apply openssl! dir (concat ["req" "-new"] (key-args key-spec)
                              ["-nodes" "-keyout" (str name ".key") "-out" (str name ".csr") "-subj" (str "/CN=" name)]))
  (spit (str (fs/path dir (str name ".ext")))
        "basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\n")
  (openssl! dir "x509" "-req" "-in" (str name ".csr") "-signkey" (str name ".key")
            "-set_serial" (serial) "-days" "2" "-extfile" (str name ".ext") "-out" (str name ".pem"))
  name)

(defn issue!
  "A certificate name with a key of key-spec, signed by issuer (a name made
   here before): a CA when ca? is true, else a server certificate for
   localhost and 127.0.0.1."
  [dir name key-spec issuer ca?]
  (apply openssl! dir (concat ["req" "-new"] (key-args key-spec)
                              ["-nodes" "-keyout" (str name ".key") "-out" (str name ".csr") "-subj" (str "/CN=" name)]))
  (spit (str (fs/path dir (str name ".ext")))
        (if ca?
          "basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\n"
          "basicConstraints=critical,CA:FALSE\nsubjectAltName=DNS:localhost,IP:127.0.0.1\n"))
  (openssl! dir "x509" "-req" "-in" (str name ".csr") "-CA" (str issuer ".pem") "-CAkey" (str issuer ".key")
            "-set_serial" (serial) "-days" "1" "-extfile" (str name ".ext") "-out" (str name ".pem"))
  name)

(defn pem
  "The PEM text of the named certificates, in the order given."
  [dir & names]
  (str/join (map #(slurp (str (fs/path dir (str % ".pem")))) names)))

(defn with-dir
  "Calls f with a fresh temporary directory, deleted afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "gumshoe-tls-"})]
    (try (f dir) (finally (fs/delete-tree dir)))))

;; ---------------------------------------------------------------------------
;; a loopback TLS server

(defn- context-for
  "An SSLContext whose key is leaf's, serving leaf and then the certificates
   named in more."
  [dir leaf more]
  (let [p12 (str (fs/path dir (str leaf ".p12")))
        rest-file (str (fs/path dir (str leaf "-rest.pem")))]
    (spit rest-file (apply pem dir more))
    (apply openssl! dir (concat ["pkcs12" "-export" "-inkey" (str leaf ".key") "-in" (str leaf ".pem")]
                                (when (seq more) ["-certfile" rest-file])
                                ["-out" p12 "-passout" (str "pass:" password)]))
    (let [ks (doto (KeyStore/getInstance "PKCS12")
               (.load (FileInputStream. p12) (.toCharArray password)))
          kmf (doto (KeyManagerFactory/getInstance (KeyManagerFactory/getDefaultAlgorithm))
                (.init ks (.toCharArray password)))]
      (doto (SSLContext/getInstance "TLS") (.init (.getKeyManagers kmf) nil nil)))))

(defn- serve!
  "Accepts loopback connections and hands each socket to handle on its own
   thread until close is called. Returns {:port :close}."
  [handle]
  (let [server (ServerSocket. 0 50 (InetAddress/getLoopbackAddress))
        accepting (future
                    (try
                      (while true
                        (let [^Socket socket (.accept server)]
                          (future (try (handle socket)
                                       (catch Exception _ nil)
                                       (finally (try (.close socket) (catch Exception _ nil)))))))
                      (catch Exception _ nil)))]
    {:port (.getLocalPort server)
     :close (fn [] (.close server) (future-cancel accepting))}))

(defn tls-server!
  "A TLS server on 127.0.0.1 that serves leaf's chain (leaf, then more) and
   closes each connection after the handshake. Returns {:port :close}."
  [dir leaf & more]
  (let [ctx (context-for dir leaf more)]
    (serve! (fn [^Socket plain]
              (let [^SSLSocket s (.createSocket (.getSocketFactory ctx) plain nil true)]
                (.setUseClientMode s false)
                (.startHandshake s)
                (.close s))))))

(defn plain-server!
  "A server on 127.0.0.1 that answers every connection with a line of
   cleartext and closes it, as a port that does not speak TLS."
  []
  (serve! (fn [^Socket s]
            (.write (.getOutputStream s) (.getBytes "220 not tls\r\n" "US-ASCII"))
            (.flush (.getOutputStream s)))))

(defn silent-server!
  "A server on 127.0.0.1 that accepts every connection and never answers."
  []
  (serve! (fn [_] (Thread/sleep 30000))))

(defn closed-port
  "A loopback port nothing listens on, as far as one just closed can be."
  []
  (with-open [s (ServerSocket. 0 50 (InetAddress/getLoopbackAddress))]
    (.getLocalPort s)))
