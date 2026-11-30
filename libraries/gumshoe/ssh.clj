;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.ssh
  "Running commands on remote hosts over SSH. Unattended by design: BatchMode
   with a short connect timeout, so a book fails fast instead of hanging on a
   password prompt, and keepalives, so a connection whose peer vanished
   mid-command ends instead of hanging on a read nobody will answer. Works
   against any distribution - all it needs is ssh on the far end (and sudo
   only for the books that ask for it).

   Every ssh argv is assembled by briko.ssh/exec-argv: the destination is
   refused unless it is host or user@host (a host starting with `-` could
   otherwise pass as an ssh option), the remote command travels as one
   argument whose words are quoted for the remote login shell, and ssh runs
   with -T -a -x and ControlMaster=no: no terminal, no agent or X11
   forwarding, and a connection of its own, whatever the ssh config says. A
   connection map opts back into a shared connection with :multiplex? true."
  (:require [babashka.fs :as fs]
            [briko.ssh :as briko-ssh]
            [gumshoe.shell :as shell]
            [gumshoe.stdout :as stdout]))

(def default-server-alive
  "ssh asks the server for a sign of life after :interval seconds of silence
   and gives up after :count-max unanswered asks, so a dead peer ends the
   command after about a minute. A connection map overrides either with
   :server-alive-interval (0 to 86400; 0 turns the keepalives off) or
   :server-alive-count-max (1 to 1000)."
  {:interval 15 :count-max 4})

(defn- setting
  "value when it is an integer from low to high, else default: a keepalive
   setting ssh or briko.ssh would refuse must not stop a book from
   connecting at all."
  [value default low high]
  (if (and (int? value) (<= low value high)) value default))

(def ^:dynamic *user-config*
  "Which ssh config to name with -F. ::probe looks for the invoking user's, nil
   names none, a string names that file. Bind it in tests so the assembled command
   does not depend on whether the machine running them has an ssh config."
  ::probe)

(defn- probe-user-config
  "The invoking user's ssh config, when it exists.

  Naming it with -F makes ssh ignore /etc/ssh/ssh_config and everything it
  includes, which is deliberate rather than incidental: ssh refuses a config file
  owned by neither root nor the caller, and inside a rootless user namespace - a
  nix-portable devshell, a container without a uid mapping - uid 0 is unmapped, so
  a perfectly correct system config resolves to an unknown owner and ssh aborts
  before it ever connects. The user's own config is owned by a mapped uid, so it
  stays readable everywhere.

  The cost is that site-wide settings are not consulted. Where a ProxyJump or an
  IdentityAgent lives in /etc/ssh/ssh_config rather than the user's config, copy
  it there."
  []
  (let [path (fs/path (System/getProperty "user.home") ".ssh" "config")]
    (when (fs/regular-file? path)
      (str path))))

(defn- user-config
  "The ssh config to name with -F, or nil for none (see *user-config*)."
  []
  (if (= ::probe *user-config*) (probe-user-config) *user-config*))

(defn target
  [{:keys [host user]}]
  (if user (str user "@" host) host))

(defn shell-quote
  "Quotes one token for the remote shell.

   ssh does not receive an argv - it joins everything after the destination into a
   single string and hands that to the login shell, which splits it again. So an
   argument containing a space arrives as several arguments unless it is quoted
   here. `vtysh -c 'show evpn mac vni 4208'` is the case that matters: unquoted,
   vtysh reads 'show' as its command and the rest as stray arguments, and prints
   nothing at all."
  [token]
  (shell/quote-token token))

(defn exec-options
  "The briko.ssh/exec-argv options for connection: quiet, the config
   *user-config* names, a five second connect timeout, the keepalives of
   default-server-alive or the connection's own, and a shared connection
   only when the connection says :multiplex? true."
  [connection]
  (let [config (user-config)]
    (cond-> {:quiet? true
             :connect-timeout-s 5
             :server-alive-interval-s (setting (:server-alive-interval connection)
                                               (:interval default-server-alive) 0 86400)
             :server-alive-count-max (setting (:server-alive-count-max connection)
                                              (:count-max default-server-alive) 1 1000)
             :multiplex? (true? (:multiplex? connection))}
      config (assoc :config config))))

(defn ssh-args
  "The ssh argv that runs command-args, a non-empty sequence of words, on
   connection's host, assembled by briko.ssh/exec-argv with exec-options:
   ssh's own options, '--', the destination and the remote command as one
   argument, each word quoted for the remote login shell. Pure. Throws
   briko.ssh's refusal for a destination that is not host or user@host and
   for an empty command, before anything runs."
  [connection command-args]
  (briko-ssh/exec-argv (target connection) (mapv str command-args) (exec-options connection)))

(defn- refused-destination
  "briko.ssh's reason for refusing connection's destination, or nil when
   ssh-args can be assembled for it."
  [connection]
  (try
    (ssh-args connection ["true"])
    nil
    (catch clojure.lang.ExceptionInfo e
      (if (briko-ssh/refusal? e) (ex-message e) (throw e)))))

(defn connects?
  "Whether `ssh <host> exit 0` succeeds; false for a destination ssh-args
   refuses, without running anything."
  [connection]
  (and (nil? (refused-destination connection))
       (zero? (apply shell/exit-code-of (ssh-args connection ["exit" "0"])))))

(defn can-sudo?
  "Checks passwordless sudo without ever prompting - a password prompt under
   BatchMode would just hang or fail, so -n (non-interactive) is the only
   safe probe. False for a destination ssh-args refuses."
  [connection]
  (and (nil? (refused-destination connection))
       (zero? (apply shell/exit-code-of (ssh-args connection ["sudo" "-n" "true"])))))

(defn check-connection?
  "Prints the connectivity check, and the sudo check only when the connection
   declares it needs sudo (:needs-sudo? true). Returns true when the host is
   usable for what the book will do. A destination ssh-args refuses fails
   the check with briko.ssh's reason and is not printed, since it may hold
   anything a flag or env.edn gave."
  [connection]
  (if-let [refusal (refused-destination connection)]
    (do (stdout/check-error "can not connect:" refusal)
        false)
    (let [connected (connects? connection)]
      (if connected
        (stdout/check-ok "can connect to" (target connection))
        (stdout/check-error "can not connect to" (target connection)))
      (cond
        (not connected) false
        (not (:needs-sudo? connection)) true
        :else (let [sudo (can-sudo? connection)]
                (if sudo
                  (stdout/check-ok "can use sudo on" (target connection))
                  (stdout/check-error "can not use sudo on" (target connection)))
                sudo)))))

(defn stdout-of
  "The trimmed stdout of command run on connection's host, \"\" when it wrote
   nothing, could not run, or ssh-args refuses the destination or an empty
   command."
  [connection & command]
  (if (or (refused-destination connection) (empty? command))
    ""
    (apply shell/stdout-of (ssh-args connection command))))

(defn stream!
  "Runs a remote command streaming its output. Returns true on a clean exit,
   false otherwise, also when ssh-args refuses the destination or an empty
   command, whose reason is printed on stderr."
  [connection & command]
  (if-let [refusal (or (refused-destination connection)
                       (when (empty? command) "the remote command must not be empty"))]
    (do (stdout/err-println refusal)
        false)
    (zero? (apply shell/run-with-output (ssh-args connection command)))))
