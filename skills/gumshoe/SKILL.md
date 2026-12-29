---
name: gumshoe
description: Investigate and operate Kubernetes clusters and the systems around them with gumshoe's books. Use when a repository is gumshoe or a casebook that depends on io.github.metio/gumshoe, when the user mentions gumshoe, runbooks, playbooks, firebooks, detectives or casebooks, or when asked to find out what is wrong with a cluster, a workload, a hostname, DNS, mail, storage, databases, GitOps controllers or backups. Covers finding the right book, running it without a terminal, reading its JSON findings, and handing changes to a human.
---

<!--
SPDX-FileCopyrightText: The gumshoe Authors
SPDX-License-Identifier: 0BSD
-->

# gumshoe

gumshoe is a library of **books**: babashka scripts that read a system and
report what is wrong, or change it safely after a human approves. As an
agent, run the read-only books (detectives and scans) freely with
`--output json`, and prepare every change with `--dry-run`. The change itself
runs only after a human confirms it at their own terminal, because every
change asks for approval on standard input and a destructive one asks for
the typed word `yes` read from the terminal itself, which no pipe can
answer (or, where the estate's env.edn sets `:confirmations
{:destructive :picker}`, a Yes/No picker that starts on No below the summary of the action).
Where that estate still gets the typed word, one line before the prompt
says why: the request names no action, nobody is at a terminal, the UI
backend does not declare `:confirm-options?`, or gum is not installed; a
setting other than `:picker` or `:typed` is named as no confirmation mode.
That line means the setting was read and declined for this run, not
ignored. Never pipe an answer into that prompt; give the human the command
instead.

## Kinds of books

- **Detectives** are read-only. They collect evidence once, run pure checks
  over it, and report findings. They can never change anything.
- **Runbooks** perform one action: cordon a node, restart a workload, take a
  backup. A runbook that changes something confirms first, verifies the
  result afterwards, and announces the change.
- **Playbooks** chain runbooks and detectives into a procedure, such as node
  maintenance or a ceph upgrade, and usually need a human at several steps.
- **Firebooks** start a contained, predictable fault for a fire drill and
  remove it again with `--extinguish`.

## Finding the book

```sh
bb run --list                # in a gumshoe clone, or a casebook with a run task
bb gumshoe --list            # in any casebook with the gumshoe task
```

Each line is a book's path, a tab, and its description, for every book on
the classpath: gumshoe's built-ins, every tool package the project depends
on, and the casebook's own books. The path is relative to the checkout the
book comes from (`runbooks/detectives/fabric.clj`,
`tools/flux/runbooks/gitops.clj`), the same in a gumshoe clone, in a casebook,
and for every gumshoe pin, so a listed path runs as printed:

```sh
bb run runbooks/detectives/fabric.clj --help
bb gumshoe runbooks/detectives/fabric.clj --help
```

Either door resolves the path to the casebook's own file of that path first
and to the classpath book listed under it otherwise, so a casebook overrides
an upstream book by placing a file at the same path; the listing then shows
the casebook's book only. A path that names no book exits 1 and prints the
closest listed paths. An absolute path runs as given.

A listed path ending in `.edn` is a book written in the experimental EDN
format (`:gumshoe/dsl :v0-experimental`): a change, a read-only
detective when it declares `:kind :detective`, which you run with
`--output json` like any detective, or a procedure of several changes,
pauses and checks under one confirmation when it declares `:kind
:procedure`, which runs as a playbook. It runs through the same
doors and takes the same `--help` and, for a change or a procedure, `--dry-run`; its first stderr line is
a note that the format may change, which is not a failure. Only `bb run`
or `bb gumshoe` runs one: bare `bb <file>.edn` does not. A file the reader
or `compile` refuses exits 1 with `refused <file>: <path>: <reason>`
before any prerequisite or cluster read.

Bare `bb <path>` is babashka loading a file from the working directory, so
from a casebook it runs only the casebook's own files and answers `File does
not exist` for an upstream book. Where a casebook's shell banner or notes
say `bb <path-to-book>`, run the listed path as `bb run <path>` instead, and
write `bb run <path-to-book> --help` into such a banner. Every hint a book
prints names a book the same way.

`bb run` in a casebook is a task of its `bb.edn`, and babashka's own `run`
answers when the task is missing. Check `bb tasks` first; the `gumshoe` task
needs no override and offers `--list` and paths too. A casebook without the
tasks needs them, as in `casebook-example/bb.edn`:

```clojure
:tasks {gumshoe {:requires ([gumshoe.main :as main])
                 :task (System/exit (main/front-door *command-line-args*))}
        detect  {:requires ([gumshoe.main :as main])
                 :task (System/exit (main/detect *command-line-args*))}
        run     {:override-builtin true
                 :requires ([gumshoe.main :as main])
                 :task (System/exit (main/run *command-line-args*))}}
```

`System/exit` carries the book's exit code to the shell, and
`:override-builtin true` silences babashka's warning that the task replaces
its built-in `run`.

Without a path, `bb run` and `bb gumshoe` take search terms for the fuzzy
finder. An option after a search term (`bb run --no-color drain --dry-run`)
exits 1 with `"--dry-run" was not read`, so the book chosen by the search
never runs without it; put the options first, or run the book by its path.

Filter the list with `grep`, then read the book's options:

```sh
bb run --list | grep -i velero
bb run <path> --help
```

`--help` lists every option with a description. Prefer this over guessing
flags, because the set of books grows with every release and differs between
casebooks.

## Running without a terminal

An agent's shell has no terminal, so give a book everything it would
otherwise ask for:

- **Pass every selecting flag.** A book picks a missing or invalid node,
  namespace or object in fzf (or a numbered list without it), and without
  a terminal it picks nothing and warns "no terminal to choose".
  `--help` names the flags (`--node`, `--namespace`, `--pod`, `--host`, …).
  A selecting flag has one short alias in every book (`-n` namespace and
  node, `-N` name, `-p` pick, …; `gumshoe.flags/aliases` holds the list).
  The aliases `--name` and Thanos' `--service` had before (`-r`, `-s`,
  `-m`) still parse, and print a deprecation note on stderr naming the
  current one; write the current alias or the long flag. A change book,
  playbook or dispatcher takes a target its flags name without asking when
  its candidates offer it, and never falls back to the picker when they do
  not. A named target the candidates leave out exits 0 only when the
  change's own already-done check holds for it (`skipped, already done:
  <step>`); otherwise it exits 1: `no <kind> <namespace>/<name> - not
  found`, the change's `refusing: <reason>` (an unhealthy cluster, a
  running operation), `<kind> <name> is present but not eligible for this
  change`, `could not tell whether <kind> <name> is already done - the
  done-check could not be read: <the read>` (run it again once the API
  answers), or, where the book cannot read the object (no typed subject, a
  multi-pick, a name without its namespace), `not found among the
  candidates`. With no target named, a book with nothing to change says so
  and exits 0.
- **Pass options only.** A book, and `./detect`, refuses any positional
  argument with exit 1 before anything runs, naming the word: babashka.cli
  stops reading options at the first one, so a `--dry-run` or `--output
  json` after it would otherwise be dropped. A boolean flag takes no value
  (`--dry-run`, or `--dry-run=false`), so `--dry-run yes` is refused too.
- **Use `--output json`** (or `edn`) on detectives and scans. Results go to
  standard output and diagnostics to standard error, so `2> scan.log | jq`
  parses the report while the log keeps the prerequisite checklist, any
  error and a change's "refusing: …" reason. A report that could not be
  written to standard output (a full disk, a closed pipe) fails the run
  with exit 1. A json or edn run, or one without a console, never asks to
  share its findings.
- **Read the exit code.** `0` means success or nothing critical; `1` means a
  critical finding, a failure, any abort, or a failed post-check. Every abort
  exits 1 whether or not anything changed: a declined confirmation, or a
  precondition that no longer held after it. A `--dry-run` of a book whose
  change runs outside a plan stops at its confirmation, prints the summary,
  ends `DRY RUN - this book supports no dry run - nothing was run` and exits
  0, unless a refusal, an unheld precondition or an error in the same run
  fails it. The final banner agrees with it: a green `DONE` only exits 0,
  and a `FAILED`, `NOT VERIFIED`, `ABORTED` or `DRY RUN failed` banner only
  exits 1. `ABORTED` is yellow when nothing was changed and red after a
  change had run.
- **Tell findings from failure.** A read-only book that did its job and
  reported critical findings ends `FINDINGS - the book ran and reported N
  critical findings, see above`; one that could not do its job (a refused
  prerequisite, an unread source, a crashed check, an unwritten report) ends
  `FAILED`, and a run with both is `FAILED`. Both exit 1 by default. Pass
  `--exit-codes detailed`, or set `GUMSHOE_EXIT_CODES=detailed` (it also
  reaches books a front door launches; the flag wins), to get `0` ok, `1`
  could not do its job, `2` completed with critical findings and nothing
  else wrong. Prefer it when you act on the exit code: `2` means read the
  findings, `1` means the result says nothing about the system. A change
  book never exits 2.
- **Skip the interactive front doors.** `./gumshoe`, `./detect`,
  `./investigate` and `./run` without `--list` are fzf menus for people. The
  drill-down of `./investigate` follows one object to the next by asking at
  every step, so an agent runs the detectives it would reach instead.
- **Check which cluster is current** with `kubectl config current-context`
  before running anything. Kubernetes books act on the current context, and
  `env.edn` picks its environment (ceph host, VPN interface) by that context.

A read-only run writes a reproducer script of the CLI calls it made and
prints its path. It copies the script to the clipboard as well only when the
user's `env.edn` sets `:reproducer {:clipboard true}` and a clipboard tool is
installed, so with that setting running books overwrites the user's
clipboard. A change book, even one that posts
nothing to the changelog (a netshoot debug pod), and any run that reached a
change write none. Every run also leaves an audit trail
under `recordings/<book>/<timestamp>/` with its inputs, selections, commands,
and outcome; the path is printed after the final banner.

Every command a book starts runs with `KUBERC=off`, kubectl plugins and
kubectl started by a shell included, so the user's kuberc (the file `KUBERC`
names, or `~/.kube/kuberc`) can neither alias a command nor default a flag
such as delete's `--interactive` or `--force`. A `--dry-run` plan is the same
with and without a kuberc, the confirmed plan is what runs, and a delete never
prompts. There is no opt-out. The reproducer and the recording's
`commands.sh` start with `export KUBERC=off`; the `would run:` lines leave it
out, so a command handed to the human from a plan reads their kuberc unless
written as `KUBERC=off kubectl …`.

Every `kubectl delete` a book issues comes from `gumshoe.deletes` and carries
`--ignore-not-found --interactive=false`: an object already gone when the
delete runs counts as deleted (the post-check still needs a read that answered
NotFound), and the delete never prompts. A target missing before the
confirmation is still refused by the book's subject check or dry run. When you
hand a human a delete from a plan, keep both flags. A casebook builds its own
deletes with `(gumshoe.deletes/effect context target options)`.

## Reading findings

```json
{"findings": [{"severity": "critical", "component": "...", "summary": "...",
               "hint": "...", "parent": "...", "since": "..."}],
 "checked": [{"name": "...", "description": "...", "capabilities": [...], "unread": true,
              "not-asked": ["no host was given"], "reasons": ["could not read ..."]}],
 "summary": {"critical": 1, "warning": 0, "info": 0}}
```

- `severity` is `critical`, `warning` or `info`. Start with critical.
- `hint` is the book's suggestion for what to do next.
- Every string in a finding is cleaned before any format prints it: escape
  sequences are removed, line breaks and tabs become single spaces (a
  multi-line message reads as one line), every other control, bidi or
  zero-width character is shown as the visible text `\uXXXX` (so
  `admin\u200B` cannot pass for `admin`), and length is bounded
  (summary 500 columns, hint 4000, any other field 2000). A text ending in
  `…` was cut, so read the object itself for the full message. A book's
  extra keys beside `findings` (such as `hosts` or `rows`) are evidence and
  are not cleaned. In `--output json` and `--output edn`, every control,
  bidi, zero-width, separator, lone-surrogate or unassigned character in
  any string is written as a `\uXXXX` escape, and a JSON or EDN reader gets
  the original text back. Other non-ASCII text such as `Größe` stays as it
  is. EDN has no escape inside a keyword or symbol, so one that would not
  read back as itself (one holding such a character, or a space) is written
  as `#gumshoe/keyword "…"` or `#gumshoe/symbol "…"`; read it with
  `gumshoe.render/edn-readers` (or `:default tagged-literal`). The EDN report
  is written by `briko.edn/write-string`, so it reads back equal whatever
  print vars are bound: a record is written as the map of its fields, and a
  value EDN has no literal for (a `java.time` value other than an Instant,
  any other object) as its string form.
  A plugin format (`report/register-format!`) receives the extra keys
  unescaped and escapes with `gumshoe.render/json-escaped` (or
  `briko.json/escape-hidden`, which it wraps) or `edn-text`.
- `parent` marks a finding that follows from another at least as severe,
  and names that finding's object as `Kind namespace/name`: a pod finding
  under its workload or node, a finding under a cause on its own object (a
  missing reference, or a controller whose pods the API server refuses), and
  a Deployment's replica or rollout finding under the `pod-creation` refusal
  of its current ReplicaSet. Fix the parent first.
- `since` is when the problem began, where the API records it.
- An unschedulable pod's finding also carries `causes`, every reason the
  scheduler gave with its node count. Its summary names the first: what
  rejected the nodes the pod could run on. A cause marked `structural` only
  counts nodes the pod's own nodeSelector or node affinity excludes, such as
  the other nodes of a DaemonSet pod pinned to one node, and comes last.
- `checked` lists every detective that ran. An entry with `unread` read
  nothing, for example because the cluster does not serve that CRD or RBAC
  refused the read, or because the scope it judges selected no subjects, or
  because one of the reads it joins did not answer, so an empty finding list
  from it proves nothing; its only findings are ones naming a read that did
  not answer. Say so when you report a clean result. An unread entry with
  `not-asked` read nothing because an input it needs was not given (a flag
  the operator did not pass); the list says which, and passing it is the
  fix. `reasons` names each read that was asked and did not answer, with
  its reason (`could not read MX example.org at 192.0.2.53 (SERVFAIL)`);
  that is a failing source, not a missing flag. An entry can carry both.
  The text report lists the not-asked checks on their own line ("judged
  nothing because an input was not given").
- A book that judges against values from its options or env.edn names a
  missing one on stderr. The fabric detective without gateway VTEPs marks
  `evpn-gateway-only-mac` `unread`, adds an `evpn-inputs` warning naming it,
  and lists where each value came from under `inputs` (`option`, `env.edn`
  or `missing`). env.edn picks its environment by kubectl context, so a
  shell without one supplies nothing from it; pass every value as a flag
  there.
- `nothing-checked: true` means no detective read anything. The book exits 1
  and the run is not a clean result; report it as unchecked, then look for
  the scope or capability that left every detective without evidence.
- `crashed: [..]` names the detectives whose check threw. Each has one
  `critical` finding, `detective failed to run - investigate its input`,
  with the error as its `hint`. The book exits 1 whatever else it found,
  because a check that could not judge its evidence has not passed. A
  finding whose severity is not `critical`, `warning` or `info` counts as
  `critical`, and its hint names the value the detective returned.
- An evidence read that does not answer within 300 s counts as not read,
  so the detectives that need it are `unread`, and stderr names the read.

## What gumshoe covers

The detectives compose from one domain to the whole cluster:

| Book | Looks at |
| --- | --- |
| `runbooks/detectives/cluster.clj` | every registered detective, except posture, the checks that exec into pods or read them through the pod proxy, and the mail, fabric and TLS chain checks, whose evidence only their own books collect; takes `--hpa-grace-minutes` like `workloads.clj` |
| `runbooks/detectives/workloads.clj` | controllers, jobs, pods, Services, their storage; an Ingress backend Service that is missing is critical, and info when ingress-nginx redirects every request of that Ingress (`permanent-redirect`, `temporal-redirect`, or a top-level catch-all redirecting `rewrite` or `return 30x` in `configuration-snippet`); an HPA whose AbleToScale or ScalingActive condition is False is critical once it has held for `--hpa-grace-minutes` (default 10, read from the condition's `lastTransitionTime` at collection time) and a warning naming its age before that, while one whose age cannot be read stays critical |
| `runbooks/detectives/pods.clj` | restart loops, image pulls, OOM kills, Pending and Failed pods |
| `runbooks/detectives/nodes.clj` | readiness, pressure, cordoned nodes |
| `runbooks/detectives/platform.clj` | control plane, nodes, calico, CSI storage; namespaces that cannot finish terminating (`terminating-namespaces`), read from the namespace's five deletion conditions: a discovery, group-version or content failure is critical at once, content or finalizers remaining warn past ten minutes from `deletionTimestamp`, and a namespace with no condition True past that grace warns on its own (`:condition nil`). A `NamespaceDeletionContentFailure` whose message is an admission denial (`admission webhook "<name>" denied the request`, `ValidatingAdmissionPolicy '<policy>' with binding '<binding>' denied request`, or `policy '<policy>' … denied request`) carries `:classification :admission-deadlock` and `:refused-by {:by :name :binding}`: the namespace controller retries the delete forever and nothing times out, so a person must amend that webhook or policy to admit the controller's deletes. One naming `failed calling webhook "<name>"` is `:webhook-unreachable` instead and ends once the backend answers. Neither is fixed by stripping the namespace's finalizer, which orphans its content in etcd. `gumshoe.admission-refusals/refusal` reads these formats from any API error message |
| `runbooks/detectives/storage.clj`, `csi.clj` | pending and unused claims, attachments, orphaned volumes |
| `runbooks/detectives/events.clj` | Warning events of the last hour |
| `runbooks/detectives/upgrade.clj` | removed APIs, webhooks, version skew, drain blockers; an admission webhook whose Service has no ready endpoint is critical when it fails closed (`webhook-backends`), and the check is unread when either webhook configuration read, the Service read or the EndpointSlice read did not answer, or no webhook configuration exists |
| `runbooks/detectives/apiversions.clj` | CRD discovery drift |
| `runbooks/detectives/security.clj`, `rbac.clj` | RBAC, pod security, network segmentation |
| `runbooks/detectives/posture.clj` | probes, image tags, replicas, PDBs, deprecated APIs, template drift |
| `runbooks/detectives/unmanaged.clj` | one namespace (`--namespace`, required): every object of every namespaced type `kubectl api-resources --verbs=list --namespaced` lists, read once per type and distinct by uid, judged by rules in order (`owner-reference`, `endpoints-of-service`, `root-ca-configmap`, `default-serviceaccount`, `legacy-token-secret`, `kubernetes-service`, `helm`, `helm-release-storage`, `flux`, `argo-cd`, `stageset`); each object no rule accepts is critical and names why and how many objects follow from it, an object whose ownerReference names an owner no longer in the namespace is unowned whatever labels it inherited, each accepted object is info naming its owner and rule, and a type that did not answer or an API group whose discovery failed is critical and keeps the namespace from being clean; Events, `metrics.k8s.io` and `crd.projectcalico.org` are not read, and the namespace being absent or discovery not answering reports that nothing was checked. A casebook adds its owners with `gumshoe.detectives.unmanaged/matching` and `(detective {:extra-rules [..]})`, and gates on `clean?` over `audit` of `gumshoe.unmanaged/inventory` |
| `runbooks/detectives/databases.clj` | CloudNativePG and db-operator; a CNPG Pooler declaring instances whose Service resolves to no ready EndpointSlice address is critical (`cnpg-pooler-endpoints`, component the Pooler), and the check is unread when the Pooler, Service or EndpointSlice read did not answer; it never execs into a pod |
| `tools/cnpg/runbooks/scan.clj` | the databases scope plus the opt-in `cnpg-connections`: a CNPG cluster whose client backends reach `max_connections` less the superuser-reserved and reserved slots is critical (component the Cluster), naming the holders split into Running pods, addresses no Running pod holds and the local socket. It reads `pg_stat_activity` with one constant read-only `psql` statement through `kubectl exec` into the primary's `postgres` container, so this book alone needs `create` on `pods/exec` and declares it as a prerequisite; a cluster it could not read is a warning naming why (exec denied or unanswered, no primary, answered from recovery outside a replica cluster), and the check is unread when no cluster was read or the Cluster, pod or connection read did not answer |
| `runbooks/detectives/observability.clj` | Prometheus, Alertmanager, ThanosRuler |
| `tools/calico/runbooks/policies.clj` | per namespace (`--namespace`, else every namespace holding one), the NetworkPolicy names of each API group apart: native `networking.k8s.io` and Calico's `projectcalico.org/v3`, each listed with its version in the request, so Calico's v1 CRD group is never read. `calico-policy-groups` gives one info finding per namespace naming each group's count (and that both enforce side by side when both carry policies), and a critical finding naming each group whose read did not answer, so the run exits 1; such a group is `unread` in every namespace, never an empty one, and a group the cluster does not serve reads `(not served)` only when discovery confirms it. The JSON report lists the reading as `namespaces`, each group `{:state :present\|:absent\|:unread :names [..] :reason}`. `gumshoe.calico.policies` (`read-groups`, `by-namespace`, `unread`, `mixed?`) is the library for a casebook that judges the mix against its own intent |
| `tools/prometheus/runbooks/scrape_targets.clj` | the opt-in `:proxy` scope: every down scrape target of every Prometheus (`scrape-targets`, warning, component `<namespace>/<name> shard <n> <scrape pool>`), its `class` read from `lastError` - `dropped` (nothing answered the connection: policy or routing), `refused` (nothing listens: the workload), `above-transport` (connected, then TLS, auth, path, status or a scrape limit), `timed-out` (`context deadline exceeded` and kin, which do not say whether the connection was made), `lookup` (the host name did not resolve) or `unknown` (quoted, never guessed) - with a hint per class. It reads each shard's `/api/v1/targets?state=active` from one ready replica through the pod proxy (`kubectl get --raw`, so it needs `get` on `pods/proxy`), falls back to the next ready replica, and reports a shard none answered, or with no ready pod, as critical (`scrape-target-shards`) while judging the others; both checks are unread when the Prometheus objects could not be listed. A casebook puts its own next steps over the defaults with `(gumshoe.detectives.scrape-targets/detectives-with {:hints {:dropped (fn [target] ..)} :extra-rules [..]})` |
| `runbooks/detectives/dns.clj` | nameservers, SOA replication, answer consistency; an NS query the entry server did not answer is a `dns-zone` warning naming the status (`could not read NS example.org at 192.0.2.53 (REFUSED)`) and leaves the per-nameserver checks unread, NXDOMAIN reads "zone does not exist on the entry server", and NOERROR without NS records "zone has no NS records" |
| `runbooks/detectives/mail.clj` | MX, SPF, DKIM, DMARC, rDNS, live SMTP/POP3/IMAP with TLS; without `--host` the services and rDNS checks are unread with `not-asked` `no host was given` and no port is probed, without `--domain` the record checks are (`no domain was given`); a DNS server that did not answer leaves a check unread with `reasons` instead. `mail-dkim` is unread when no selector answered, and `mail-rdns` when the address query or every PTR query did not answer; an address whose own PTR query did not answer is an info finding, never "has no PTR record", and a host whose address query answered with no address is a warning |
| `runbooks/detectives/tls_chain.clj` | the TLS chain each `--endpoints`/`-e` entry serves (`host`, `host:port` or `[v6]:port`, port 443 by default, repeatable; env.edn's `:tls :endpoints` otherwise), read with one `openssl s_client -showcerts` per endpoint that sends the host as SNI and offers X25519MLKEM768 first. `tls-ca-p256` is critical for every CA key on ECDSA P-256 in the chain, naming Chrome's distrust of 2027-03-15; it also finds an unserved root, whose key size it reads from the signature on the top served certificate (`served false`), while a P-256 leaf under a P-384 or RSA CA is not this finding but an info finding of `tls-server-key-p256`. `tls-key-exchange` warns when the server agreed on a group without ML-KEM although the client offered X25519MLKEM768; with OpenSSL older than 3.5, which cannot offer it, the check is unread rather than passed. `tls-validity` is critical for an expired or not-yet-valid certificate and warns within `--expiry-days`/`-w` (default 30); `tls-endpoints` warns for an endpoint that did not connect, failed the handshake or sent no certificate, and when no endpoint answered every check is unread. The JSON report lists each endpoint under `endpoints` with its protocol, cipher, group, `hybrid-offered?`, openssl's `verify` verdict and every certificate's subject, issuer, key (`algorithm`, `curve`, `curve-oid`, `bits`), `issuer-key`, signature algorithm and validity. `gumshoe.tls-chain` (`read-endpoint!`, `reading`, `parse-endpoint`) and `gumshoe.tls/chain` are the libraries for a casebook that judges its own sites |
| `runbooks/detectives/fabric.clj` | EVPN-VXLAN MAC ownership, over SSH; each `evpn-fdb-conflict` finding carries `local-uptime`, `bgp-route` (`present`/`absent`/`unread`) and `classification` (`live-misadvertisement`/`orphan`/`unknown`), and `tap-learning` and `tap-flood` (`on`/`off`/`unread`, read from the tap's own `linkinfo.info_slave_data` in `ip -d -j link show`), and its hint states the black hole as fact only when the tap reads `off`; each `evpn-static-fdb` finding is one entry with `host`, `dev`, `vni`, `mac`, `dst` and `destination` (`static`, `learned`, `local-port`, or `unread` when no row names a VTEP), its `rows` with how often one read printed each, and their `count`; each `evpn-orphan-fdb` finding names one host and one VTEP no BGP path advertises (read with `show bgp vni <vni> vtep <vtep> json`, or the single-table `show bgp l2vpn evpn route vni … vtep …` on FRR before 8.5), its `count` of learned `dst` rows naming that VTEP and the distinct `macs`, with or without a local tap, `local-tap-macs` (the collisions `evpn-fdb-conflict` reports), `owned-elsewhere` (guests another scanned host holds as local, which makes it critical), and each row and `bridge-rows` with its delete command; a VTEP whose path count could not be read gives a warning that its rows are unjudged, never an orphan, and the hint of an orphan finding names the change book `runbooks/fabric/clear_orphan_fdb.clj`, which takes `--vtep` (an address spelled as `bridge fdb show` prints it after `dst`; another spelling of it is refused naming that one) and `--hosts` (else env.edn's `:evpn :hosts`, failing without either), deletes per MAC the `dst` row and its bridge rows on the overlay device, one command each with a row already gone counted as deleted, only on hosts where BGP read 0 paths for the VTEP in every VNI its rows lie in, lists a host whose table or count did not answer as unjudged and deletes nothing there, refuses a VTEP any host reads a path for, keeps tap rows and static or permanent pins, reads every host again after the confirmation and refuses when the VTEP is advertised again or a touched host's rows changed, post-checks each touched host with `evpn-orphan-fdb` and `evpn-fdb-conflict`, and skips a VTEP already cleared as done; the fabric detective takes `--hosts`, `--vni`, `--gateway-vteps` and `--guest-mac-prefixes`, each overriding env.edn's `:evpn` value; it also reads every VNI a host's VXLAN devices carry (`ip -d -j link show type vxlan`) and `evpn-vni-coverage` names those beyond the configured ones as info, while `--configured-vnis-only` reads only the configured VNIs and gives each host carrying another one a warning that its verdict is incomplete; a device list that did not answer, or a device listing no VNI, is a warning too; when no host answered, the checks over the MAC and fdb tables are unread |

Posture findings describe risks that may be deliberate choices, so they run
only when posture is asked for. A check that execs into a pod registers into
the opt-in `:exec` scope, so neither its scope's book nor the whole-cluster
scan runs it; the one book that adds it with `:detectives` beside its `:scope`
declares `:kubectl-can-exec ["pods"]`. A check that GETs a pod's own HTTP API
through the pod proxy registers into the opt-in `:proxy` scope the same way,
and its book declares `pods/proxy`. The `:mail`, `:fabric` and `:tls-chain`
scopes are opt-in as well: their evidence comes from dig, openssl and SSH in
their own books, and a cluster scan has no collector for it.

Each tool package under `tools/<name>/` brings a `scan.clj` for its system,
registers its detectives into the scopes above, and adds runbooks for its
common actions. In the cluster they cover Argo CD, calico (including Whisker
flow logs), cert-manager, Cluster API, CloudNativePG, Crossplane, db-operator,
external-dns, Flagger, Flux, Gateway API, JaaS, Karpenter, Kueue, Loki,
Prometheus, StageSet, Strimzi, Thanos, Traefik, and Velero. Outside it they
cover ceph and OpenNebula over SSH, Matrix homeservers, restic repositories,
the nginx/php-fpm upload limit chain of an app (PHP's limits come from
php-fpm itself, `php-fpm -i` with each pool's overrides from `php-fpm -tt`,
and a warning names limits read only from the CLI's `php -i`; when nginx or
PHP did not answer, `upload-limits` warns that the effective limit is
unknown and judges only the side that answered), and host facts from
node_exporter: `tools/node-exporter/runbooks/facts.clj` reads every host's
CPU count, memory, kernel, OS and exporter health through PromQL and compares
the reporting hosts with a file of declared names (`--declared`), with the
rows as `hosts` in its JSON report. A scope covers a tool only when
its plugin namespace is listed under `:plugins` in `env.edn`. The focused
`scan.clj` works without that.

The generic runbooks under `runbooks/` act on nodes (cordon, drain, taints,
apiserver restart) and workloads (scale, restart, pause, resume, rollback).
Others roll back Helm releases, stamp or strip Helm's ownership on objects a
chart must adopt in place (`runbooks/kubernetes/helm/stamp_ownership.clj` and
`unstamp_ownership.clj`, see below), retire a HelmRelease without an
uninstall so the objects another writer took over survive
(`tools/flux/runbooks/flux/retire.clj`, see below), uninstall a Flux-managed
Helm release for good (`tools/flux/runbooks/flux/uninstall.clj`, see below), rename a ListenerSet's listeners to
the section names its routes attach to
(`tools/gateway/runbooks/rename_listeners.clj --pick "ListenerSet <ns>/<name>"`,
see below), drive CronJobs, remove finalizers, delete
objects and volumes, renew certificates, recreate ACME orders, query etcd,
silence alerts, export Grafana dashboards, and open netshoot debug sessions. `./run --list` is the complete
and current list.

## Preparing a change

1. Find the book and read `--help`. For a playbook or a mutation book it
   lists what the book picks, each step in order, where it asks for
   confirmation and pauses, what it verifies, and what it needs.
2. Run it with every selecting flag and `--dry-run`. It prints the
   confirmation it would ask and each command it would run (`would run:
   kubectl cordon worker-3`), and changes nothing: no prompt, no announcement,
   no post-check. It still checks each step's precondition. A banner naming
   steps whose precondition does not hold, with exit code 1, means the real
   run would stop there, unless an earlier step of the same playbook creates
   what that step needs. A banner ending `not rehearsed: <step>`, also with
   exit code 1, names steps whose work is a legacy `:execute!` function:
   nothing of them ran and the rehearsal cannot show what they would do
   (ceph `upgrade`, db-operator `connect`, `admin_connect` and `restore`,
   prometheus `delete_metric`); the steps after them are still shown. A `DRY RUN stopped by an unexpected error` banner
   means the rehearsal itself broke and the plans after the error were never
   shown, and a `DRY RUN failed` banner means it stopped before showing its
   plan, for example because a read did not answer; read the error before
   relying on the plan. A book that changes something without posting to
   the changelog (etcd `check_performance`, netshoot `run`) is bannered as
   a change too. A playbook passes its
   pauses under `--dry-run`, and prints `would wait: <step>` with each check
   and its timeout for a wait step, polling nothing; a
   real run without a terminal stops at the first pause with a `PAUSED`
   banner naming the `--from-segment` that continues after the human acted.
   A change whose `--help` says `skips it, asking nothing, when …` is
   already done when its post-checks hold: the run, rehearsal included,
   prints `already holds: <check>` and `skipped, already done: <step>`
   instead of a plan. A playbook stopped part-way can therefore be run
   again from the top: its confirmation marks the steps that took effect
   `(already done)`, each is judged again when reached, and a playbook with
   nothing left prints `every change of this playbook is already done -
   nothing to confirm` and asks nothing. A rehearsal judges no change done
   after one it would run or a pause it would wait at.
3. Show the human the plan and the command without `--dry-run`, written so
   they can run it in their own session, for example
   `! bb run runbooks/kubernetes/nodes/cordon.clj --node worker-3`.
4. After they run it, check the outcome with the matching detective. Each
   effect that changes something prints its own `▸ <command>` line before it
   runs, and a warning its command wrote (`Warning: …` from a deprecated API
   or a Warn-mode admission policy) follows that line, two levels in and
   marked as a finding; a post-check shows the warnings of its reads under
   its row in the post-check list, and an investigation names each warning by the
   evidence read that produced it (`🔶 endpoints: Warning: …`). The
   final banner says what the run did: `DONE - applied and verified` is the
   only one that promises its post-checks held (with `; skipped as already
   done: …` naming the steps it found done), `DONE - applied, NOT confirmed
   (best effort): <check>` exits 0 but names a `:soft?` post-check that ran
   out its time without holding, a check named `nothing to verify: …` whose
   set of subjects was empty, or an outcome nothing records (cnpg
   `reload`: CloudNativePG writes nothing when it acts on one), so confirm
   that by hand, `DONE - already done, nothing
   was changed - skipped: …` changed nothing because every change was
   already done, and the run's `recordings/…/meta.edn` lists those steps
   under `:skipped`; `DONE - applied; this book has
   no post-checks` verified nothing, `NOT VERIFIED - the change ran, but a
   post-check did not hold: <check>` (or `N post-checks did not hold: <a>;
   <b>`) names each post-check that failed, and a `FAILED after N effects` banner
   names where it stopped while the effects before it stay applied. Notes
   in a plan only print and are never counted as applied effects. A banner
   naming `a step whose effects are unknown` means a legacy `:execute!`
   step ran before the failure, so something may have changed. Lines
   under a failed banner headed `Recovery:` are the stopped step's guidance:
   what the half-applied state means and how to bring the system back. A
   step that stopped before any effect of it ran - declined at its
   confirmation, refused, or its precondition no longer holding after
   it - did none of the work its guidance describes and prints none of
   its own. A
   mutation book without its own `:recovery` that fails after applying an
   effect prints generic guidance there instead, starting `This change
   declares no recovery guidance`: which effects stayed applied, where it
   stopped or which post-check did not hold, and where to look (those
   messages, the changelog entry, the object on its cluster). In a
   playbook the stopped step's guidance is followed by the playbook's own,
   which names what the run still leaves parked (a HelmRelease suspended, a
   node cordoned), or, when the playbook declares none, by the effects its
   earlier steps applied. Read them to the human before anything else is
   run.

A book whose change cannot be expressed as a plan says under `--dry-run` that
it does not support a dry run, prints the confirmation summary, runs nothing
and exits 0: a confirmation reached under `--dry-run` is never answered, and
the run ends `DRY RUN - this book supports no dry run - nothing was run`. A
sweep of `--dry-run` across books can therefore take exit 1 as a real
problem - a refusal, an unheld precondition, a step it could not rehearse or
an error - and needs no exception for such a book. The etcd performance
check, the setup wizard and `share` print what they would run or write
instead and exit 0. Interactive sessions
(`netshoot`, `psql` connections, `upterm` sharing) are for the human
entirely. `runbooks/collaborate/share.clj` refuses to share a terminal unless
`--with <github-user>` names who may join or the human passes `--open`; never
pass `--open` on their behalf, since an open session lets anyone holding the
connect string type into a shell with their credentials.

## Prerequisites and configuration

Every book checks its tools, their versions, connectivity, secrets, the
directories its options name, and permissions before it acts, and prints a checklist naming what is missing.
A book that names a host to ping (`:can-ping-using-ipv4`, `:can-ping-using-ipv6`)
also requires `ping`, so a machine without it fails the checklist as `tool: ping`
and leaves the host unchecked rather than reporting it unreachable.
With breto, `eval "$(breto env)"` puts every tool a book needs on `PATH`.

`env.edn` (optional, gitignored, built by `bb run runbooks/setup/init.clj`)
holds per-host settings: environments selected by kubectl context, ceph mgr
hosts, VPN interfaces, the secrets provider (`:gopass`, `:pass`, `:passage`,
`:pasejo` or a `:command`), announcers, plugins, and the theme. A missing
file means no configuration and never an error. The first env.edn that exists
in the search order (`GUMSHOE_ENV`, `./env.edn`,
`$XDG_CONFIG_HOME/gumshoe/env.edn`, `~/.config/gumshoe/env.edn`) is the one
read, even when it is broken: a file that does not read as one EDN map (at
most 1 MiB and 64 levels, nothing after the map, no tag but `#inst` and
`#uuid`) is
named on stderr with the parse error, nothing of it applies, and the
"suitable Kubernetes cluster" prerequisite refuses every cluster until it is
fixed, and every book that reaches a cluster is blocked before it starts. A
top-level `:require-known-cluster true` checks every book that reaches a
cluster against the known clusters, even one that declares no
`:cluster-capabilities`, and fails that check when env.edn names no cluster.
`:pre-hooks {:fail-closed [:estate/lock]}` names pre-hooks the estate
requires: each runs fail-closed, and every book is blocked while one is not
registered. A part of the wrong
shape (`:environments` or `:defaults` that is not a map, a `:select` that is
not a map, `:plugins` that is neither a namespace nor a list of them) is ignored with a warning on
stderr naming it, and the rest of the file still applies. A part that could
name a cluster fails closed: a `:clusters` that is not a cluster name string
or a list of them, or a dropped `:environments`, environment or `:select`,
makes the "suitable Kubernetes cluster" prerequisite refuse every cluster the
readable part does not name. `:announce` takes one announcer map with a keyword
`:type` or a list of them; any other shape refuses a change
before anything runs. The setup wizard refuses to rewrite an `env.edn` that
does not read whole, names the sections to fix, and writes nothing. Secrets come from the
password manager at runtime and never appear in process arguments.

## Extending gumshoe

A team keeps its own books in a **casebook**, a repository whose `bb.edn`
depends on a pinned gumshoe release and puts its own `runbooks`, `playbooks`
and `firebooks` on `:paths`; `casebook-example/` is a template. Books are
mostly data:

- a detective book is `(detective/book {:description … :detectives …})`.
  Evidence from outside the cluster's resources comes from `:collect (fn
  [opts] evidence)`, returning nil when it can not collect after printing
  why; `:around (fn [opts run] …)` wraps it in a port-forward or connection
  check and calls `(run opts)`, and `:extra (fn [evidence] map)` adds rows to
  the json/edn report. A detective that reads another kube context than the
  current one takes `:kube-context (fn [opts] …)` as a change does (see
  below), so its banner, its cluster-capability check, its reads and its
  report name the one pinned context; a `:collect` or `:around` then asks
  `gumshoe.kube-context/current-context` for the context to read, since
  `kubectl/current-context` reads the kubeconfig's current one. Checks
  whose `:requires` all came back nil are marked unread, so a collection that read nothing fails with "nothing was
  checked". `:requires` must name the evidence keys as the collection
  returns them, keywords or strings. A check that judges a chosen set of
  subjects names their keys as `:judges` and is unread when every one is
  empty; a check that joins several reads (a Pooler to its Service and the
  Service's EndpointSlices) names them as `:joins` and is unread when any
  one of them is nil, so a read that did not answer never reads as an empty
  side of the join. The engine keeps no finding of an unread check except
  those its `:detect` marks `:reports-unread true` - findings that say which
  read did not answer and why - and a crash; the marker is removed from the
  report. Guard `:detect` anyway, returning nothing unless
  `(gumshoe.evidence/joined? evidence reads)` holds, so it is correct when
  called directly; name the reads once in a var and use it for `:joins`,
  `:requires` and that guard.
  Join every read whose absence would turn an object into a missing one or
  leave part of what the check covers unjudged (a kind of binding, a kind
  of owner), and leave out a read judged only when it answered, one that
  only adds to a hint, or one that a cluster may not serve.
  Reads judged only when they answered, of which any one is enough (the
  ServiceAccount, Secret, Service and namespace reads a pod template is
  judged against), go in `:consults`: the check is unread when every one is
  nil, an empty list still counts, and its `:detect` guards with
  `(gumshoe.evidence/consulted? evidence reads)`.
  A collection reading a command's output out of a container uses
  `kubectl/exec-answer`, nil unless the command exited 0 (a PostgreSQL
  server's connections come from `gumshoe.postgres/connection-reading`,
  which runs the constant `connection-sql` read-only and parses it with
  `parse-connections`, nil unless the rows add up to the total); `exec-stdout`
  returns whatever reached stdout, so a failed command reads as an empty
  answer. Keep a value nobody read nil in the evidence rather than
  substituting the program's default for it, and apply the default only
  when the program answered without setting the value.
  A read from any source can instead be a three-state result of
  `gumshoe.reads.result` (`:present`, `:absent`, `:unread` with a
  `:reason`), which `gumshoe.reads` builds for kubectl and
  `gumshoe.dns/lookup` for dig (NOERROR with records present, NXDOMAIN or
  NOERROR without records absent with the `:status` kept, any other status,
  no header, a failed dig or a name dig may not be asked about unread). An
  answered DNS result carries `:items`, the record data, and `:records`, one
  `{:name :ttl :type :data}` per answer line with `:ttl` an integer, `:type`
  dig's uppercase string and the trailing dots kept; a CNAME chain answers
  with every link, so filter on `:type`. Read them with `dns/records!`, which
  throws for an unread result as `items!` does. A SERVFAIL is unread with
  `:reason` and `:status` "SERVFAIL"; a timeout is unread with a `:reason`
  starting "dig exited" and no `:status`. The
  engine and `evidence/joined?` count an `:unread` result as a read that did
  not answer, like nil (`joined?` is `evidence/answered?` over each read).
  A read the collection never made because an input was not given is
  `(result/not-asked ref "no domain was given")`: `:unread` with
  `:not-asked true`, so every gate refuses it as it refuses a failed read,
  and the report marks the check `not-asked` with the reason instead of
  calling it unread for a failing source. Collect it in place of nil and
  print nothing about it during collection. Judge with `present?`/`absent?`/`unread?` instead of
  `(and (some? x) (empty? x))`, and name the read in a finding with
  `result/unread-line-of`. `object!`, `items!` and `value!` throw an
  exception carrying `:gumshoe.reads/unread` and `:gumshoe.kubectl/unread`;
  catch it with `result/unread-exception?`, which recognises either key, and
  throw your own with `result/unread-exception`, so a post-check or a
  change's reads hold on it whatever the source. A report that names a read
  it could not make and carries on reads `(result/answer r)`: the `:value`
  of a derived result, else the `:items` of a list result, else the
  `:object`, and nil for an absent object read and an unread result alike.
  Do not write `(when (answered? r) (value! r))` or fall back to `items!`
  for it: the first drops a present object nobody derived, and the second
  answers a truthy `[]` for a derived absent object. `(result/combined
  results f)` joins several reads under the first read's ref; an unanswered
  combination is the failing read itself, ref included.
  `(detective/check-step {:title … :detectives … :blocking? false})` is the
  playbook step for the same;
- a book derives the options its select reads instead of writing them:
  `(def selection {:mode … :label … :flag …})` and `:options
  (select/options selection {…})`, where the map adds the book's own
  options and rewords a select flag's `:desc` without touching its alias or
  coercion. Each select flag gets its short alias from
  `gumshoe.flags/aliases`, so it is the same in every book and steps from
  different tools join in one playbook; a new select flag gets its entry
  there, and `select/options` refuses two options sharing an alias when the
  book loads. A bespoke book declares its select once without
  `:candidates` and adds them at the pick, `(select/pick (assoc
  node-select :candidates …) opts context)`;
- `--help` lists options in the order of the option map's keys: a select's
  derived flags first, then the book's own, then the standard flags. A map
  literal of more than eight entries is a hash map and loses that order, so
  a book with more options writes them as `(flags/ordered :url {…} :flavor
  {…} …)` and joins option maps with `flags/merge-ordered`, never a plain
  `merge`; conformance notes a book whose options lost their order
  (`:option-order`), once per book file however many of the option maps
  it declares or merges lost it, naming the size of each;
- a uniform change is `(mutation/book {:select … :confirm … :effect …
  :verify …})`. Conformance requires each spec to carry a readable
  `:confirm {:action …}`, an explicit `:destructive?` true or false,
  `:prerequisites`, an `:effect`, and a `:verify` or, for a change with
  nothing to check afterwards, `:no-verify "why"`. A destructive spec also
  needs a guard judged again after the confirmation: a `:refusal` over the
  state it rests on, or a `:subject`/`:subjects` the engine reads again and
  pins, or `:no-guard "why"`; give it both where you can, so a target that
  was deleted, replaced or left the state it was offered in is refused with
  a reason naming it. The engine judges `:refusal` (and a `:precondition`,
  folded into it) twice with the same `(fn [ctx])`: before the confirmation
  over the derived context, with `:recheck`'s map merged over it, so the
  operator is never asked to approve a change that will be refused, and
  again after it over fresh reads; a subject or pinned object that is not
  there is refused before the confirmation too. Write the refusal as a
  pure judgement of `ctx` (it may read, never write); what it prints shows
  only when it refuses before the confirmation, and after the confirmation
  as before. A refusal that must tell the two apart reads
  `mutation/*phase*` (`:derive` before, `:judge` after). A spec that
  refuses for several reasons declares `:problems (fn [ctx] -> [message
  …])` instead of printing reasons and gating on a `:precondition`: the
  engine prints each message as its own `refusing: <message>` line and
  refuses on the same sequence, so the list the operator reads is the list
  the gate decided on; an empty sequence lets the change run, and under
  `--dry-run` the messages say why a real run would not run the step. It is
  judged after `:refusal`, before and after the confirmation, and reads
  nothing: it runs inside `gumshoe.offline/forbidding`, so whatever it
  judges is declared in `:reads` and arrives in `ctx`. It fails closed: nil,
  a value that is not a vector or list, a message that is not a non-blank
  string, a throw, or a read each refuse the change with a reason naming
  that. `normalize` refuses `:problems` beside `:precondition`. A playbook
  run that a refusal stopped ends with a banner naming the step, as
  `FAILED - refused at "<step>" (2 problems) - …`. A rehearsal and a
  change a playbook's confirmation covered judge once. Its effect plan (`[[:kubectl "cordon" node]]`) runs,
  dry-runs, or is collected in a test. An `:effect` returning one effect,
  such as a bare `(effect/note …)`, runs as a plan of one; anything else
  that is not a plan, a keyword, a map or a plan holding a non-effect, is
  refused with an error naming the step and the fix, `effect/plan`, before
  the step asks for confirmation or runs any of it. A plan holding an op no
  interpreter knows (a typo, or a custom effect whose plugin did not load)
  is refused the same way, naming the op, under `--dry-run` too. In a
  playbook the steps before it have already run. Its `:derive` reads the cluster
  under `kubectl/*strict-reads*`, as `:select` does, so a read there that
  did not answer stops the book with "could not read what the change rests
  on" before the confirmation, and the `:precondition` never judges an
  object nobody could read (a `NotFound` answer still derives nil). The
  `:precondition` reads strictly too: a read in it that did not answer
  refuses the change with "refusing: could not read what the precondition
  rests on". Every post-check in `:verify` runs under the same binding, so a
  read that did not answer counts as not yet verified: a check asserting an
  absence (a taint gone, a resource resumed) waits for an answer and fails
  at its timeout instead of holding on the nil a failed read returns, while
  a `NotFound` answer still reads nil and confirms a deletion. A `:soft?`
  check still turns that timeout into a warning, and the run's banner then
  says the change was not confirmed instead of verified. An outcome the
  system records nowhere is declared with `(verify/unobservable "<what>"
  "<why>")` beside the checks that can be observed: a `:soft?` check that
  never holds, so the banner says NOT confirmed instead of a check passing
  on the change's own write. A check about every member of a set declares the
  set, `{:description "…" :over coll-or-thunk :each pred}`, never `(every?
  pred planned)` inside its `:check`: over an empty set it is recorded as
  `nothing to verify` (unconfirmed), `judge-done` does not count it as
  holding, and a wait step fails on it, so an empty plan can never pass as
  verified or done. Reads over SSH, among them
  every `gumshoe.ceph` read, ignore the binding, so a check built on them
  still has to tell a failed read from an empty one itself
  (`ceph/ceph-json-result` returns `{:ok? :doc}` for that, and
  `ceph/unarchived-crashes` shows the shape a book reads: `{:crashes [..]}`
  when ceph answered, `{:unread "why"}` when it did not, so a book refuses
  instead of reporting "nothing to do"). A hand-written book that reports on
  every object of a type reads it with `(kubectl/read-all context type)` in
  the same shape, `{:doc ..}` or `{:unread "why"}`, and fails the run with
  "could not read the <type> of the cluster - <why>" instead of printing an
  all-clear;
- a change's confirmation (what it and `--dry-run` list) starts with lines
  derived from its plan (`gumshoe.touched/lines`): one line per object the
  `:effect` touches, `<verb> <type> <namespace>/<name>` (`delete secrets
  shop/a`, `helm rollback helm-release shop/web`), and an effect whose
  objects cannot be told - a delete by `--selector`, an apply by `-f`, a
  create by `generateName`, an effect type registered without `:touches`
  or acting on no cluster object - as its own description line, so no
  effect is left out. A change without `:items` confirms those lines and
  each pick they do not already contain (its picks alone when the plan
  names nothing). A declared `:items` follows them, and a derived line
  it repeats word for word is listed once, where `:items` puts it;
  `:items-mode :replace` makes `:items` the whole list instead. Of the
  three things an item can be, only one belongs in `:items` by default:
  (a) a list of the objects the effect acts on (`<target>: delete
  <type>/<name>`, a "no leftovers found" line) is what the derived lines
  already say - leave it out, since a hand-written copy is the half that
  can disagree with the plan; (b) a consequence no argument names (the
  host stops serving until the chart is installed, the volumes survive and
  the next step drops them, a value valid only for the role that existed
  when it was written) is what `:items` is for, and extends the derived
  lines; (c) a review of content the one effect line would collapse (every
  resolved value of an instance with its dotted path, secret keys by name)
  takes `:items-mode :replace`, and is then held to the plan with
  `covers!` below;
- a change's `:items` and its
  `:effect` (what runs) compute the plan from the one context the `:derive`
  phase read, and read nothing themselves. The engine runs both inside
  `gumshoe.offline/forbidding`: a kubectl, ssh or other command, or an HTTP
  request, started from either refuses the change before the confirmation
  with `refusing: its :items reached outside the process: not running
  '<argv>': …`, and nothing of it ran. Move such a read into `:reads`,
  `:values`, `:derive` or a `:subject`, and take the value from the
  context. Test that the items list every object the effect touches with
  `(gumshoe.plan/covers! spec {:target … :opts …})` inside a
  `deftest` (it compares what the confirmation lists, so it can fail only
  for a change whose `:items-mode :replace`, or for an effect it cannot
  tell), with the commands answered as the cluster would: bind a
  scripted runner around it with `(gumshoe.shell/with-runner
  (gumshoe.testing.commands/answering (fn [& argv] {:exit 0 :out …})) …)`,
  which answers every captured command (each kubectl and ssh read) from
  the function, or any `briko.process.fake` runner. An ssh read reaches
  the function as `ssh <options> -- <destination> <remote command>`, the
  remote command one argument quoted for the remote shell
  (`gumshoe.ssh/ssh-args`, built by `briko.ssh/exec-argv`): match its
  words through `(gumshoe.testing.commands/words argv)`, or take
  `[destination words]` from `(gumshoe.testing.commands/ssh-remote argv)`,
  instead of looking for a word in the argv itself. Streamed and relayed
  commands (`run-with-output`, `run-attributed`, every effect) run through
  the same runner: `(gumshoe.testing.commands/streaming (fn [& argv]
  exit) runner)` answers those from the function and hands captured ones
  to `runner`, so a test needs no `with-redefs` of `gumshoe.shell`. It runs
  `:derive` once, then `:items` and `:effect` over that context, and fails
  naming each object missing from the items (`secrets shop/b`), each
  effect whose objects it cannot tell (pass `:touches (fn [effect] ->
  refs)` for those), or a read either callback made. Objects are compared
  by namespace and name, not by type;
- a change whose effect patches or deletes a fixed set of objects declares
  them as data under `:touches`, one list of refs per verb (`gumshoe.touches`):
  `{:patch [{:type "persistentvolumeclaims" :name "data"} {:type
  "queues.rabbitmq.com" :name "events" :if-served true}] :delete [{:type
  "configmaps" :namespace "shop" :name "legacy"}]}`. `:patch` covers
  `kubectl patch`, `annotate` and `label`; a ref without `:namespace` stands
  for its object in the namespace the change acts on, and `:if-served true`
  marks a type only some clusters serve. `change/normalize` joins the
  checklist it derives (`touches/prerequisites`: each type under
  `:kubectl-can-patch`, `:kubectl-can-delete` or their `-if-served` key) into
  `:prerequisites`, so the spec does not restate those types, and
  `playbook/all-prerequisites` joins it for every step. A declaration that
  is not one is refused when the book loads, naming each defect, and
  `compose` joins the declarations of its parts. `plan/covers!` and
  `plan/check` hold a spec that declares `:touches` to it: each object a
  `kubectl patch`, `annotate` or `label` effect touches must be declared
  under `:patch`, each a `kubectl delete` touches under `:delete` (same name,
  same plural, and the declared namespace where it names one), and the
  failure lists the others as `patch persistentvolumeclaims shop/cache`;
- a post-check fails closed. A check about the state of an object (resumed,
  schedulable, unfenced, Ready) judges it through
  `(verify/object-holds? object pred)`, which is false for nil, because a
  `NotFound` answer reads nil and an object that is gone is in no state.
  Only a check whose success is an absence (deleted, gone, nothing left)
  holds on `NotFound`; it confirms the absence with
  `kubectl/confirmed-gone?`, which needs an answer whatever the binding, and
  declares `:verifies-absence? true`. A check that the object a change
  deleted is gone uses `(mutation/gone-or-terminating? context ref object)`
  with the object the operator confirmed: it also holds when the object
  read under that name is terminating, or carries another uid, because a
  controller may re-create it at once (`mutation/another-object?` tells
  the two apart). Over several named objects (a purge's
  leftovers) it uses `(reads/all-gone? context refs)`, or the post-check
  `(reads/all-gone-check context refs)`, which holds only when every read
  answered and none of them exists; its counterpart `reads/some-exist?`
  asserts a presence. A read that did not answer satisfies neither, so
  neither is ever written as the negation of the other; the pure halves
  over results are `reads/all-absent?` and `reads/some-present?`.
  `(verify/fail-closed-findings checks)`
  runs checks once against a cluster that does not answer and once against
  one holding nothing, with every captured command answered by a scripted
  runner, and names each
  check that holds where it must not; a casebook can call it from its own
  tests, as gumshoe's mutation-book harness does for every book. It also
  runs each check in mixed worlds, where each kubectl get the check makes
  separately does not answer, answers NotFound or answers with a bare
  object, and reports `:answer :mixed` for a check that held while one of
  its reads went unanswered but fails once that read answers: a check, or
  a quantified check's `:over`, that falls through from a read that did not
  answer to a sibling that did. The finding names the `:world` it held in,
  the `:silent` read and the `:answered` world where it failed. The worlds
  are enumerated as the check makes its reads, varying at most 6 distinct
  reads per check (`{:max-reads n}` as a second argument);
  `verify/mixed-worlds` lists them, and leaves stopped by the bound carry
  `:truncated? true`;
- a post-check never takes the change's own write for its result: a claim
  requesting the new size proves only that the patch landed. It waits for
  what the cluster reports in turn (a capacity, a status, a condition), and
  judges conditions and events against the object as read right before the
  effect, so evidence the object carried already decides nothing. A check
  can name a state it can no longer reach with `:abort (fn [] -> reason)`,
  ending the wait at once, and say how it last stood with `:detail (fn [] ->
  text)`, printed under a timeout. `storage/kept-claim-verdict` is the
  pattern: a pure verdict over the claim now, the events and the baseline
  the change's `:refusal` read (`storage/kept-claims-baseline`);
- a change that acts on one object declares it as `:subject {:type
  "cronjobs"}`, with `:parse` for a pick of another shape (`gumshoe.pick`
  has `namespaced`, `cluster-scoped`, `(kinded kind->type)` and `(typed
  types)`; a parser may name the `:type` itself, and whatever else it
  returns, such as a finalizer or an instance, stays on the ref), `:invalid` for the reason
  a pick that does not parse is refused, and `:facts` for what outside the
  spec the change rests on. The engine reads the object strictly before
  `:derive`, hands every callback `:ref` and `:object`, pins the ref, and
  reads the object again before `:refusal`, a `(fn [ctx] reason-or-nil)`
  whose reason it prints as "refusing: …"; a post-check reads it with
  `(mutation/read-subject ctx)`. So the book writes no fetch, pin or refusal
  printer of its own, and keeps `:precondition` for any other check
  (`tools/argocd/runbooks/refresh.clj` is the short example). The
  confirmation items, the plan and the post-checks are built before the
  refusal runs, but never for a pick that does not parse: `mutation/parse-pick`
  judges every pick first, in `run!`, `run-on!` and each playbook step, and
  refuses one that does not parse before anything is read or confirmed. With
  a `:subject` it is refused with `:invalid`; without one a `:namespaced`
  pick must be `<namespace>/<name>`, a `:many` pick a non-empty collection of
  non-blank strings and any other pick a non-blank string, so a book that
  reads `:target` itself never sees nil or blank text.
  The pin compares uid and generation. An object the API server gives no
  generation is compared by resourceVersion, so any write to it, status
  included, refuses the change; for a type that splits spec from status
  but has no generation, such as a Node, whose status the kubelet writes
  every few seconds, add `:compare :spec` to the subject (or to a
  `:subjects`/`:pin` ref) and the pin compares uid and spec instead,
  refusing as "its spec changed after the confirmation: taints"
  (`gumshoe.steps.nodes/node-subject`; the values are in
  `gumshoe.change/comparisons`, and an unknown one is refused). A type whose
  CRD declares no status subresource, such as an Argo CD Application, raises
  its generation on every status write, so it is listed in
  `gumshoe.change/types-without-status-subresource` and compared by spec
  whatever it declares; `:compare :spec` does the same for a type not
  listed there (`gumshoe.change/comparison` decides). Metadata is
  outside `:spec`, so judge a label the change needs in `:refusal`, which
  sees the object read again, or name it with `:facts`.
  A change whose subject is no single object, such as a Helm release kept
  as many Secrets, uses `:refusal` alone (`runbooks/kubernetes/helm/rollback.clj`);
- a change that acts on several objects at once - an adoption stamping a
  volume claim, a database and the host's routes - declares them as
  `:subjects (fn [ctx] -> refs)`, each ref `{:type :name :namespace?}` with
  optional `:facts` and `:optional? true` for an object that may be absent.
  The function sees the pick as `:target` (and `:ref`/`:object` with a
  `:subject`), and a `:many` select may declare it. The engine reads every
  object strictly before `:derive`, hands the callbacks `:refs` and
  `:objects` in the declared order (nil for an absent optional one), reads
  them all again before `:refusal` and `:precondition`, and pins each, so
  the change is refused naming the object that moved, as "refusing:
  databases.kinda.rocks moodle/moodle: its spec changed after the
  confirmation (generation 1, now 2)". A required object that did not exist
  at the confirmation refuses, and so does an optional one that appeared
  after it. It composes with `:subject` and `:pin`; a post-check reads the
  set with `(mutation/read-subjects context refs)`;
- a change splits what it derives by when it is true. `:reads {name (fn
  [ctx] -> value)}` are live state the change rests on and no `:subject` or
  `:subjects` covers (which storage locations are available, whether a
  listener drifted): each is read strictly before the confirmation, after
  the subjects, all at once, bound in `ctx` under its name, and, when the
  spec has a `:refusal`, read again after the confirmation so the refusal
  judges the fresh value under the same name. `:items`, `:announce`,
  `:effect` and `:verify` keep the value the confirmation showed; a
  post-check reads the live one with `(mutation/read-again ctx :name)`.
  `:values {name (fn [ctx] -> value)}` are fixed by the run - a timestamp, a
  generated backup name, an operator's choice, a snapshot the confirmation
  lists - and computed once, after the reads, never again; a value sees the
  subjects and the reads, never another value. In a playbook the first
  change keeps the values its judgement before the playbook's confirmation
  computed. Classify a read that only feeds the confirmation items as a
  value, so it is not read again for nothing
  (`tools/velero/libraries/gumshoe/velero/action_books.clj` has both). A
  name is a keyword, never one the engine binds itself (`:context`,
  `:target`, `:ref`, `:object`, `:refs`, `:objects`, …), and never in both
  maps;
- a change that is idempotent and whose end state is cheap to read
  declares `:done true`: when every post-check its `:verify` returns already
  holds, each attempted once with strict reads before the confirmation, the
  run skips the change, asks nothing, records it under `:skipped` and
  returns true. `:refusal` is judged only for a change that is not done, so
  "it is suspended already" becomes a skip. `:done (fn [ctx] -> bool)` adds
  a judgement over the derived context to the post-checks and never
  replaces them; a destructive change with a `:done` function needs a
  `:verify`, and `:satisfied?` is an alias. A read that did not answer is
  never done: the change then runs as one that is not done, after saying it
  could not tell. Toggle pairs declare it for both sides (`:done false` in
  the declaration opts out), and so do the node steps, `workloads/scale`
  and the cnpg fence books. Write `:done` only where a post-check that holds
  means the change has nothing left to do: a restart's "rolled out" holds
  before the restart too. In a playbook a change judged done alters
  nothing, so the change after it is judged before the confirmation as the
  first one would be;
- `:derive (fn [ctx] -> map)` and `:recheck (fn [ctx] -> map)` are the
  older spelling and keep working; a spec writes them or named `:reads` and
  `:values`, never both, since a map they return could hide a named entry.
  A change whose judgement rests on reads no `:subject` or `:subjects`
  covers reads them
  again after the confirmation with `:recheck (fn [ctx] -> map)`. `:derive`
  runs once, before the confirmation, so without it `:refusal` and
  `:precondition` judge the state the operator was shown, not the state the
  change meets. `:recheck` runs right before `:refusal`, after the subject
  and subjects are read again, receives that context (the derived values
  and the fresh `:object`/`:objects`), and its map is merged over it for
  `:refusal` and `:precondition` only; `:items`, `:announce`, `:effect` and
  `:verify` keep the derived values the plan was built from. Where every
  derived value is a live read, name one function as both `:derive` and
  `:recheck`; to compare the confirmed value with the current one, return
  the current one under its own key. Its reads are strict, so a read that
  did not answer refuses before any judgement, and a spec with `:recheck`
  needs a `:refusal` or `:precondition` (else it throws). The drift checks
  of `:subject`, `:subjects` and `:pin` still follow the judgement. Reads
  before the confirmation run with `mutation/*phase*` bound to `:derive`,
  reads after it to `:judge`;
- each of those two phases binds a fresh `kubectl/*read-cache*`, so an
  object read by the subject read and again by `:derive`, or by `:refusal`
  and again by a drift check, is fetched once per phase. No read after the
  confirmation is served from a read before it, and post-checks run outside
  both phases, so every poll reads the cluster. Subjects are read
  concurrently, and the `:judge` phase fetches the objects it is about to
  judge at once. A `:derive` or `:recheck` that makes several independent
  reads issues them together with `(gumshoe.concurrent/values {:a #(read-a
  context) :b #(read-b context)})`, which returns `{:a … :b …}`. It runs on
  `briko.concurrent`, at most two more reads than there are processors at
  once (pass `{:parallelism n}` as a second argument for another bound);
  its workers carry the phase, the cache and the strict binding along, it
  starts no read after one failed, and it rethrows a strict read's
  `::kubectl/unread` unwrapped;
- a change that acts on something other than the cluster of the kube context
  - an SSH host, a storage cluster - names it with `:connect (fn [opts] …)`,
  which checks the connection and returns `{:context … :cluster …
  :announce-as …}` or nil. The candidate query, every callback and the
  effect receive that `:context` (an ssh connection for `gumshoe.ceph`), the
  confirmation names `:cluster`, and the changelog names `:announce-as`,
  defaulting to `:cluster`; nil stops the book before anything is listed.
  `gumshoe.ceph/connect` is the ceph one (`tools/ceph/runbooks/osd_in.clj`).
  `:subject`, `:subjects` and `:pin` read with kubectl, so a spec with
  `:connect` takes none of them and re-checks its object in `:precondition`. A change nobody else
  needs to hear of, such as a netshoot debug session, sets `:announce?
  false` and runs as a read-only book does (`runbooks/kubernetes/netshoot/node.clj`);
- a change on a kube context other than the current one names it with
  `:kube-context (fn [opts] …)`, which returns a context name from the
  parsed flags (or nil for the current one), so a book can offer
  `--context`. A mutation spec, a playbook, a dispatcher and a detective
  book each take it.
  The run resolves it once from the kubeconfig, without contacting any API
  server, before the prerequisites, and pins it
  (`gumshoe.kube-context/*pinned*`): the cluster and permission
  prerequisites, the candidate query, the `:subject`, `:subjects` and
  `:pin` reads, `:reads`, `:values`, `:derive`, the effect and the
  post-checks all receive that `:context`, and the confirmation, the
  changelog and the announcement environment name its cluster from the
  kubeconfig. A name the kubeconfig does not hold stops the run before any
  read. Without `:kube-context` a change, playbook or dispatcher resolves
  the current context once and pins it the same way, so switching contexts
  in another terminal mid-run moves nothing; a detective book without one
  pins nothing and reads the current context as each read finds it. A step inside a pinned playbook that names a different
  context is refused, so a step shared with a standalone book takes the
  same `:kube-context` as the playbook. `:connect` and `:kube-context`
  exclude each other, and a `:derive` may not return another `:context` or
  `:cluster`. A callback that calls `kubectl/current-context` itself
  instead of using its `:context` bypasses the pin; code without a
  `:context` of its own, such as a detective's `:collect`, asks
  `gumshoe.kube-context/current-context` and `current-cluster`, which
  answer with the pin;
- every spec shape above is an alias of one canonical change map, and
  `gumshoe.change/normalize` maps a spec onto it before the engine reads it
  (its docstring lists the map and the aliases): `:subject`, a `:subjects`
  function and `:pin` become entries of a `:subjects` vector, each naming
  `:from :pick`, `:target` or `:reads`; `:precondition` becomes part of
  `:refusal`, refusing in flow's generic words; a top-level `:empty-message`
  moves into `:select` (so a select's own `:empty-message` now shows for a
  mutation book too); `:announce? false` becomes `:announce false`; `:derive`
  and `:recheck` become the reserved entries `change/derive-entry` of
  `:values` and `change/recheck-entry` of `:reads`. Old keys
  keep working. A spec naming one thing two ways - a canonical `:subjects`
  beside `:subject` or `:pin`, two different empty messages, an `:announce`
  message beside `:announce? false` - or one the engine cannot run (a
  `:recheck` with no `:refusal` or `:precondition`, a `:subject` on a `:many`
  select, `:connect` with any subject, `:derive` or `:recheck` beside named
  `:reads`/`:values`, a name both maps bind or one the engine binds) is
  refused when the book loads, and
  the conformance gate reports it as `is refused: …`. So is a key that is
  neither canonical, an alias nor a playbook change step's `:outline` or
  `:outline-now`: a misspelt hook such as `:verifyy` or `:preconditionn` is
  refused by name, with the permitted key it most likely misspells, instead
  of being carried while the change runs without it, and `compose` refuses
  it in a part. `gumshoe.change/permitted-keys` (the union of
  `canonical-keys`, `alias-keys` and `step-keys`) is the set to check a
  spec against, and `change/unknown-keys` returns what normalize would
  refuse. A qualified keyword key is carried untouched;
- a change to one object can be written as plain EDN and compiled with
  `(gumshoe.dsl/compile data)` into that canonical map (README "Changes
  written as data"; `tests/edn-books/runbooks/kubernetes/cronjobs/suspend.edn`
  is a whole one). The format is experimental and may change in any
  release: a change declares `:gumshoe/dsl :v0-experimental`, and anything
  else is refused. Saved as an `.edn` file below a book root, it is a book
  that `bb run` lists and runs and `bb verify` judges like a Clojure book,
  so keep data files outside book roots. The file is read as plain EDN
  only (no tagged literals, at most 64 KiB and 32 levels deep, number
  literals at most 100 characters), and
  functions a casebook registers load from a plugin named in `env.edn`.
  A change's `[:list "type" {:namespace …}]` read takes `:selector` and
  `:field-selector` expressions as a detective's does; one that does not
  evaluate to a non-blank string refuses the change as a read that did not
  answer, never widening the list.
  `[:each <read> {:state … :max n} [:kubectl <verb> …] …]` acts on every
  object a `:reads` entry returned (`[:present [{:type … :name …}]]` reads
  the named objects that exist): the confirmation lists each, an object in
  its state is skipped, each is pinned and post-checked, an object that
  appeared after the confirmation refuses the change, a read past `:max`
  (25) refuses it before asking, and an empty read is done. `:pin [{:type
  … :name …}]` pins objects other than the subject, and `:problems` refuses
  with every message its entries give. `[:note "template"]` prints the
  filled template as a line of the plan and changes nothing: a change
  whose every effect is a note needs no `:state`, is never skipped as
  done, and a note stands beside an `:each`, never inside one.
  `[:kubectl :exec {:pod e :container e :command ["program" e …]}]` runs
  an argv in the pod and container the data names (the namespace the
  subject's unless `:namespace` says): the program is a literal string and
  never a shell, `env` or `busybox`, the confirmation and `--dry-run` list
  the kubectl command, a name Kubernetes does not allow or an argument that
  is no string refuses before and after the confirmation, it is destructive
  unless `:destructive? false` beside `:opt-out {:destructive "why"}`, needs
  `:kubectl-can-exec ["pods"]`, and takes a `:state` or `:opt-out {:verify
  "why"}`; choose the pod in `:reads` with a selected `[:list "pods" …]`.
  `[:effect <type> arg …]` names an
  effect type registered with `gumshoe.effect/register-effect-type!` and
  its `:args` (a file write, or a commit with `gumshoe.git`'s
  `:git-pull` and `:git-commit-push`), on the subject or inside an
  `:each`; its arguments are expressions that never read, the confirmation
  and `--dry-run` show its `:describe`, and a type not registered with
  `:destructive? false` asks for the typed yes and a `:recovery`.
  `:state` (of the change or of an `:each`) is one `{:holds … :says …
  :timeout … :interval …}` or a vector of them: each is its own post-check
  with its own window (`:timeout` at most 3600 s, `:interval` at most 300 s
  and never above the timeout), every one runs, the skip and `[:state]`
  hold only when all hold, the banner names each that failed by its
  `:says` (so two may not say the same), and `:holds :absent` stands
  alone and holds once the confirmed object is terminating, answered
  NotFound or was replaced by another uid under its name. A registered effect type has no post-check of its own; prove a
  file or commit it writes with a `:state` predicate, or keep the book in
  Clojure.
  A detective is data as well: `{:gumshoe/dsl :v0-experimental :kind
  :detective :description … :prerequisites … :reads {…} :checks […]}`
  compiles with `(gumshoe.dsl/compile-detective data)` into the spec
  `detective/book` takes, and an `.edn` book declaring it runs, lists and
  reports as any detective book
  (`tests/edn-books/runbooks/kubernetes/nodes/cordoned.edn`). It is
  read-only: every key of a change is refused by name, and its checks run
  inside `gumshoe.offline/forbidding`. Reads are `[:list "type"
  {:namespace …}]`, `[:get "type" name {:namespace …}]`, `[:present …]`
  and `[:call <:read function> …]` returning `gumshoe.reads` results;
  `:namespace` is required (`:cluster`, `:all` for a list, or an
  expression). A check is `{:name :description :severity :each? :expect
  :says :hint? :component? :since? :empty-is-clean?}` and reports where
  `:expect` does not hold, per object of an `:each`, else once; predicates
  read `[:read :name …]`, `[:opt …]`, `[:field …]`/`[:each …]` inside an
  `:each`, and `[:present :name]`/`[:absent :name]`. A check resting on a
  read that did not answer is `unread` in `checked` and concludes nothing,
  the json and edn report list each read's state and reason under `reads`,
  and an `:each` over no object is unread too unless it says
  `:empty-is-clean "why"`. `(dsl/register-detective! scope compiled)`
  joins its checks to a scope, refusing a detective that reads a flag.
  A procedure is data too: `{:gumshoe/dsl :v0-experimental :kind
  :procedure :description … :target … :prerequisites … :confirm {:action
  …} :recovery "…" :steps […]}` (or `:phases [{:phase :name :title "…"
  :steps […]} …]`) compiles with `(gumshoe.dsl/compile-procedure data)`
  into the spec `playbook/book` takes, and an `.edn` book declaring it runs
  as a playbook (`tests/edn-books/playbooks/kubernetes/workloads/cold-restart.edn`).
  A step is a change map without `:gumshoe/dsl` and `:target`, compiled
  with every safeguard of a change; `[:pause {:says "…" :until [{:read
  [:get …] :holds … :says …}] :unattended :continue}]`, where
  `:unattended` requires `:until` and a pause means a person must act;
  `[:wait {:title "…" :until […]}]`, which polls those checks until they
  hold or time out, asking nothing and changing nothing, for state a
  controller brings about; or `[:check {:title … :reads … :checks
  … :blocking? …}]`, a detective that may read `[:target]`. It asks once,
  listing every step with what its data says it does and the objects of
  the change judged before the confirmation, typed yes when any step is
  destructive; each later change is judged when reached. A stopped run's
  guidance names the steps finished, the one stopped at and those not run,
  and a run started again skips the steps that took effect. Steps share no
  data: naming another step's `:reads` or `:values` is refused, so a step
  reads again what an earlier one made, and an `:each` snapshot is named
  for its step (`:gumshoe.dsl/step-2-each-0`) so steps compose.
  Prefer a Clojure book for anything an operator relies on until the
  vocabulary is reviewed. Declare the target with its `:type` (or a registered `:parse`;
  add `:compare :spec` for a target such as `"nodes"` that has no generation), the
  `:state` the change brings about, `:refuse` entries, `:confirm` and
  `[:kubectl :patch|:scale|:annotate|:delete …]` effects; `compile` derives
  the pin, the fail-closed post-check, the skip as done and, for a delete,
  the typed confirmation, and requires `:recovery` for a destructive change.
  A delete beside `:confirm {:destructive? false}` is refused in the words
  `normalize` uses, unless the change opts out with `:destructive`; a
  compiled delete carries the destructive mark, an opted-out one none.
  `[:kubectl :delete {:cascade :orphan}]` (or `:foreground`, `:background`)
  passes kubectl's `--cascade`; an orphan delete leaves the dependents
  running, such as a Deployment's pods through a cutover, and stays
  destructive. Any other `:cascade` is refused at `[:effect i 2 :cascade]`.
  A path step is a keyword, a string or an index; a string step that a map
  does not hold reads its keyword, so `[:object :metadata :annotations
  "example.com/frozen"]` reads that annotation of a parsed object. A
  template placeholder splits its path at every dot, so it reads such a
  key only through a `:values` entry. `[:kubectl :scale]` names the
  target as `<:type>/<name>`, its type as written.
  Opting out of any of these takes `:opt-out {<safeguard> "why"}`; strict
  reads have no opt-out. Logic beyond the vocabulary is a library function
  registered with `gumshoe.dsl.registry/register!` under a keyword and its
  kind, and called as `[:call :ns/name arg …]`, never inline code. An
  unknown key, word, name or argument count is refused when it compiles,
  with a message naming its path; read that path rather than guessing;
- a pair of books that set one boolean state and set it back - suspend and
  resume, pause and resume - is one `(toggle/pair {…})` declaration from
  `gumshoe.toggle`, returning `{:on <spec> :off <spec>}`: the shared spec
  with its `:subject`, then `:refusal`, `:items`, `:effect` (or a merge
  `:patch`) and `:applied?` as functions of the object or context and the
  wanted state, and each side's words under `:on` and `:off`. The builder
  writes the candidates (by default the objects `:refusal` lets through),
  the fallback items, the announcement and one post-check; each book is
  `(mutation/book (merge steps/suspend-cronjob {:description "…"}))`,
  where the library names each side as a var, `suspend-cronjob` being
  `(:on cronjob-suspending)`, because conformance reads `(merge <var> {…})`
  (`gumshoe.steps.workloads` holds the CronJob and Deployment pairs);
- a playbook is `(playbook/book {:select … :confirm … :steps […]})`, whose
  steps are mutation specs, checks, wait steps and pauses; it derives its prerequisites
  and options from the steps and asks for one confirmation. Before that
  confirmation it judges every change's pick and the refusal of the first
  change unless a waiting pause or a wait step comes before it
  (`playbook/prejudgeable`); a change after another change, a wait step or
  a waiting pause is judged only when reached, because its evidence is what the run is about to change. A
  wait step, `{:title "…" :wait (fn [ctx] post-checks)}`, runs one post-check
  or a vector of them through `verify/all`, asking, announcing and changing
  nothing; it fails closed on a read that did not answer, refuses a wait
  with no check or a `:soft?` one, and declares nothing but `:wait` beside
  `:title`, `:prerequisites`, `:options` and `:recovery`. A
  driver that confirms a segment itself calls `(playbook/prejudge! steps
  ctx waits-first?)` before its confirmation. A change step's `:outline`
  (lines) shows under it in the confirmation and `--help`, and its
  `:outline-now (fn [ctx] lines)` shows under it in the confirmation over
  the context the judgement before it derived, inside `gumshoe.offline`;
  `:report-progress true` adds the steps finished, stopped at and not run
  to the guidance of a run that stopped;
- a playbook or dispatcher whose select leaves out what is already done or
  not eligible declares, beside its `:select`, a `:subject` that reads a
  named target and a `:done` that judges the whole procedure took effect
  on it, so `--namespace X` reports `no Namespace X - not found`, `present
  but not eligible`, or `skipped, already done` (exit 0) instead of the
  generic `not found among the candidates`:

  ```clojure
  (playbook/book
   {:select {:mode :one :label "Namespace" :flag :namespace
             :candidates (fn [context] (unadopted-namespaces context))}
    :subject {:type "namespaces"}
    :done (fn [{:keys [object]}] (= "true" (get-in object [:metadata :labels :adopted])))
    :confirm {:action "adopt the namespace" :destructive? true}
    :steps […]})
  ```

  `:done` receives the context the subject read made (`:object`, `:ref`,
  `:target`, `:opts`); `playbook/pick-spec` builds what `mutation/pick!`
  judges. A playbook without a `:subject` reads the target by the
  `:subject` of its first change step that has no `:select` of its own;
  only the playbook's `:done` can call a named target done;
- any step whose failure leaves a system parked or half-owned - a controller
  suspended, a finalizer stripped, an owner removed before its replacement
  exists - carries `:recovery`, a string or `(fn [ctx] …)` returning one,
  which the run prints under the `FAILED` banner when it stops at that step
  after an effect of it was attempted; a step declined at its own
  confirmation, refused, or aborted because its precondition no longer held
  after the confirmation ran none of its effects and prints no `:recovery`
  of its own, while the playbook's standing guidance below still covers
  what earlier steps applied.
  A function receives the step's context with `:applied`, runs at the
  failure, and can read the cluster to say what is still suspended and give
  the commands that undo it; one that throws leaves the banner intact and
  says the guidance could not be rendered. A mutation book carries
  `:recovery` the same way. A mutation without `:recovery` that fails after
  applying an effect prints the engine's generic guidance
  (`mutation/fallback-guidance`: the effects that stayed applied and where to
  look) in its place, and a dry run prints none. Once a playbook run changed
  something, the playbook's own `:recovery` - its standing guidance for the
  state the steps leave, read at the failure - follows the stopped step's,
  so a caller's step added at a position keeps telling the operator what
  stays suspended; a playbook without one names the effects its earlier
  steps applied instead (`playbook/compose-recovery`, a pure function of the
  run's state). Give a playbook whose steps park something a standing
  `:recovery` that reads that state, and keep each step's own to what its
  failure means. `gumshoe.tools.flux-storage/recovery` (which of the
  HelmRelease and its owner stay suspended) and
  `gumshoe.steps.nodes/maintenance-recovery` (whether the node stays
  cordoned and the pods a drain still evicts) are the examples. A rollback
  step at the end never runs, because the run stops at the first failure;
- a firebook is `(firebook/book {:description … :drill "crash-loop" :fire
  "a crash-looping deployment" :manifests […] :expect {:detectives
  pods/detectives :fire? (fn [finding ctx] …) :timeout 180}})`. A
  kubernetes drill names only its manifests: the builder applies them
  inside the `fire-drill` namespace and deletes that namespace on
  `--extinguish`, both as effect plans behind a confirmation, so
  `--dry-run` shows either and changes nothing. After the ignite the
  burning check runs the `:expect` detectives over fresh evidence until
  one reports a finding `:fire?` accepts about an object of the drill
  namespace; after the extinguish the out check waits until none does.
  Evidence a detective read nothing from never passes either check, and
  the out check never passes on evidence whose required keys all came
  back empty (an fdb table with no rows, a listing with no items) unless
  the drill says why that shows the fire is out, as `:expect
  {:empty-is-out "why"}`; a kubernetes drill says so because its
  extinguish first confirms the namespace is gone. Every expected
  detective therefore declares `:requires`. Both stages are mutation
  specs (`firebook/stages`) run by `mutation/run-on!`, so a drill's
  `:reads` and `:refusal` guard both stages before and after the
  confirmation; a kubernetes drill refuses a `fire-drill` namespace that
  lacks gumshoe's `app.kubernetes.io/managed-by` label, and conformance
  judges each stage as it judges any change spec. Any other drill
  declares `:derive` (returning `:target`, `:system` and, for kubectl,
  `:context`), `:ignite`, `:extinguish` (with its `:recovery`) and an
  `:expect :collect` that throws `(firebook/unread msg)` when it could
  not read; `firebooks/fabric/stale_fdb_entry.clj` is the example;
- a dispatcher is `(dispatch/book {:select … :classify (fn [ctx target] key)
  :routes {key {:playbook …}}})`, one front door that runs the playbook a
  subject's kind routes to; its own `:subject` and `:done` judge a named
  target its select leaves out, as a playbook's do;
- a bespoke or read-only book picks its subject from a cluster read with
  `(select/pick {:mode … :label … :candidates (fn [context] names)
  :empty-message … :on-empty :fail} opts context)`, which lists the
  candidates under strict reads and returns the pick or nil after printing
  why: "could not list the … candidates", the `:empty-message` (as an error
  with `:on-empty :fail`), or "no … selected". A book that needs the objects
  behind the names reads them in a `delay` its `:candidates` derefs and
  derefs it again after the pick; `gumshoe.etcd/pod-select` and
  `etcdctl-action` are the example;
- a library playbook that takes a caller's steps does so at named
  positions, never by matching a title: it pairs each step with the position
  that follows it, `[[position step] …]`, and builds its steps with
  `(playbook/with-extra anchored extra {:of "the … steps" :refuse (fn
  [position step] why-or-nil)})`, which throws on an unknown position as the
  book loads. `gumshoe.tools.flux-storage` builds `(playbook-with
  {:after-volumes [step]})` this way from `positions` (`:after-suspend`,
  `:after-workloads`, `:after-volumes`, `:after-storage`, `:after-resume`),
  refusing a destructive step at `:after-resume`. A casebook that needs only
  some of its steps, in its own order or under its own confirmation, takes
  the parts instead: `read-owners`, `owners-refusal` and `sole-owner` (the
  Kustomization or ResourceSet whose `status.inventory` lists the
  HelmRelease), `quiet?`, `quiet-revisions?` and `action-running-refusal`
  (whether a Helm action is running: a pending revision younger than
  `spec.timeout`, dated as `helm/changed-at` dates it, and one with no
  readable timestamp counts as running; an unread storage is never quiet),
  `read-release-objects`, `released-by?` and `claimed-from-template?` (the
  Helm-stamped workloads and claims, and the claims StatefulSets made from
  their `volumeClaimTemplates`), and the fragment builders
  `report-step`, `suspend-owner`, `suspend-release`, `delete-workloads`,
  `delete-volumes`, `delete-storage`, `resume-release` and `resume-owner`.
  Each builder takes one `observe!` - share one `(observer)` across a run,
  so the template claims are still found after the workloads step - and
  returns a step without `:title` or `:confirm :action`, which the caller
  composes in: `(change/compose {:title "…" :confirm {:action "…"
  :destructive? true}} (storage/delete-volumes observe!))`. The deleting
  fragments refuse on an unanswered read and while a Helm action runs, and
  their effects are marked destructive; `{:recovery f}` as a second argument
  replaces the default recovery text;
- a step a runbook and a playbook share lives in a library, and the runbook
  names its description beside it, `(mutation/book (merge nodes/cordon
  {:description "…"}))`, so `./run --list` reads it without loading the book;
- the step libraries build the acting half of common steps - `:items`,
  `:effect`, `:verify`, and the `:values` they need - which a step combines
  with its own title, confirmation, reads, values, `:refusal` and
  `:recovery` through `(gumshoe.change/compose own-keys (builder …))`:
  `(gumshoe.steps.objects/delete {:objects (fn [ctx] …) :none "…" :timeout
  …})` deletes `{:type :namespace :name}` objects without waiting and proves
  each gone with a read that answered. Its effect is marked with
  `gumshoe.change/destructive`, so the step asks for a typed yes whether
  the caller composes or merges it and leaves `:destructive?` out or says
  true, and in a playbook its own `:separately?` confirmation asks for one
  too. A caller saying `:destructive? false` beside a marked effect is
  refused when the spec is normalized or composed, in any order or
  grouping of the parts, with `the :effect gumshoe.steps.objects/delete
  destroys what it acts on, and the :confirm says :destructive? false, …`;
  drop the `false`. A mutation book is refused as it loads, a playbook
  before its confirmation, and conformance reports it as `is refused: …`.
  A builder whose effect destroys what it acts on marks its effect the same
  way, `(change/destructive "my.ns/builder" (fn [ctx] …))`, naming itself
  for that refusal, instead of returning a `:confirm` of its own, which a
  caller's `merge` would overwrite with its action; `gumshoe.steps.flux/suspend`,
  `resume` and `reconcile` take `{:object (fn [ctx] {:kind :type :namespace
  :name}) …}` for any kind in `flux/suspendable` or a ResourceSet, and
  `reconcile` waits for `status.lastHandledReconcileAt` to equal the token
  it stamped. `resume` and `reconcile` declare the token as the value
  `:timestamp`, bound to the shared `steps.flux/timestamp`; a step with its
  own token passes `:token :its-value-name` and the builder declares none;
- `gumshoe.change/compose` combines specs key by key, so a builder's
  fragment and a step's own keys never overwrite each other as `merge`
  does: `:reads`/`:values` merge by name (a name bound to two different
  functions is refused, the same function is one entry), every part's
  `:refusal` is judged in part order and the first reason refuses,
  `:verify` and `:items` concatenate, `:done` holds only when every
  part's does (a part without one is neutral), `:target` subjects
  concatenate and a ref two parts compute is refused, `:confirm`'s `:destructive?` and `:separately?` are OR-ed (a part's `:destructive? false` beside a marked effect is refused, even when another part's `true` absorbed it),
  `:prerequisites` and `:options` join, `:no-verify`/`:no-guard` reasons
  join and are refused beside a `:verify` or a guard, and every other key
  (`:effect`, `:select`, `:title`, `:recovery`, …) is single-valued, two
  different values refused. It accepts the aliases, skips nil parts, is
  associative, and leaves the whole-change checks (`:done true` without
  `:verify`, …) to `normalize` when the spec runs or its book loads. A
  plain `merge` keeps one side's `:values`, `:refusal` or `:verify` and
  drops the other's without a word, so a step built from a builder is
  composed, never merged;
- a bespoke book calls `runbook/execute!` with its own `:action`. One whose
  work before the confirmation goes beyond a select - a second pick, a plan
  it validates and refuses before asking - builds a mutation spec from what
  it found and runs it with `(mutation/run-on! spec target opts
  announcement-data)`, so the change still pins its `:subject`, dry-runs and
  records its `:recovery`. A plan whose recovery depends on where it stopped
  is built from steps `{:effect … :stage …}`, and its `:recovery` reads
  `(storage/progress steps applied)` to name what ran and where it stopped
  (`statefulsets/enlarge_volumes`, `prometheus/set_capacity`);
- status conditions are read through `gumshoe.conditions`, never by hand:
  `(conditions/condition o "Ready")`, `by-type`, `holds?` (True), `status?`
  (`(status? o "Ready" "False")` for an explicit failure), `ready?`,
  `first-false`, `stale?` (generation not yet observed), a tolerant
  `minutes-since` and `first-line`. A missing condition is neither True nor
  False, and the first of a repeated type counts. Node conditions are judged
  by their polarity, never by testing status True: `node-problems` lists a
  node's problem conditions with their summaries, and `node-polarity` and
  `node-condition-problem` judge one. A post-check that waits for
  Ready is `(conditions/ready-check {:description … :timeout … :interval …
  :fetch #(kubectl/get-namespaced-resource …)})`;
- an option naming a checkout or another directory the book reads goes in
  `:prerequisites {:existing-paths [:fahrplan {:option :k8s-deployments
  :writable true}]}`: a keyword requires an existing directory, the map form
  also requires it writable. The value resolves against the working
  directory, with a leading `~` as home, and a missing path, a file or an
  unwritable directory is a failed line in the Prerequisites checklist naming
  the option, so the run stops before the action. An option left without a
  value passes with a note; mark it `:require` in `:options` when the book
  cannot run without it. A book that hands the value to a process resolves
  it with `(prerequisites/directory-path value)`, the path the check judged;
- a book that writes into a git checkout and commits takes its git
  handling from `gumshoe.git` and writes none of its own. Requiring it
  registers `[:effect :git-pull dir]` (`git -C dir pull --ff-only`) and
  `[:effect :git-commit-push dir message paths]` (`git add -- paths`,
  `git commit -m message -- paths`, `git push`, stopping at the first
  failure, nothing for an empty list), both `:destructive? false`, so the
  pull and the commit are lines of the confirmed plan. Its `:problems`
  come from `(git/checkout-problems {:label … :dir … :expected <remote
  URL> :writes paths})`, `[]` when the checkout may take the plan: a
  remote other than `:expected` (`canonical-problems`, comparing
  `normalize-remote`, which equates scp, ssh, https and git URLs and a
  trailing `.git`), commits the upstream lacks (`ahead-problems`), and
  written paths already dirty (`collision-problems`). The readers
  `status`, `remote-url` and `ahead-count` return nil when git could not
  answer, and each check refuses on nil: an unreadable status, a missing
  remote or a branch without an upstream is a problem, never a pass. The
  pure parsers keep that rule: `dirty-paths` and `collisions` return nil
  for a nil status and `[]` for a clean one; `porcelain-path` names the
  second, existing path of a rename or copy and unquotes C-style quoted
  paths (octal bytes as UTF-8); `collisions` compares by path segment, so
  `tenants/a` never matches `tenants/abc` and an untracked `tenants/a/`
  covers the files beneath it;
- a PromQL read goes through `gumshoe.promql`: `(promql/endpoint {:url …
  :flavor :thanos})` (or `:prometheus`, `:mimir` with `:tenant`), then
  `(promql/query! ep "…")`, which returns `{:ok true :series […]}` or `{:ok
  false :error …}` and never throws; Thanos is asked to refuse partial
  answers, so a missing store fails the query instead of shrinking a count;
- an HTTP read goes through `gumshoe.http` (`fetch`, `request`), built on
  `briko.http`, and never throws: the URL must be https, or plain http to a
  loopback address such as a port-forward on `127.0.0.1`; plain http to any
  other host, or a URL carrying user info, answers `{:reachable false
  :error …}` without connecting. Up to five redirects are followed, never
  from https to http, and `Authorization` is dropped when one leaves the
  origin. `:json` is nil unless the whole body is one strict JSON value.
  `http/fetch-lines!` reads a stream (a watch endpoint) through
  `briko.http` under the same URL rules, until `:max-lines` or its
  deadline, and answers with the lines that arrived and `:truncated
  :deadline` or `:max-lines` when the stream was still open. A stream that
  breaks off, or an error page that does not end by the deadline, answers
  `{:reachable false :error …}`;
- JSON from a command or kubectl is read with `gumshoe.json/parse-strict`
  or `parse-or-nil` (on `briko.json`): one RFC 8259 value, read whole, no
  key named twice, no raw control character, within the limits of its
  source (`json/command-output`, 256 MiB; `json/kubectl-output`, 256 MiB
  and 128 levels). `kubectl/parse-json` answers nil for anything else, so
  such output is no evidence rather than a crash;
- a book that collects rows passes them to the machine formats with
  `(detective/report! detectives findings output {:hosts rows})`;
- a gate, refusal or post-check that must tell an absent object from a read
  that did not answer reads through `gumshoe.reads`, never the plain getters
  (`get-namespaced-resource`, `get-cluster-resource`, `get-all`,
  `get-namespaced`), which return nil for both. `(reads/namespaced-object
  context ns type name)`, `(reads/cluster-object context type name)`,
  `(reads/object context ref)` and `(reads/listing context {:type :namespace
  :selector})` (`:namespace :all` for every namespace) return `{:state
  :present|:absent|:unread …}` with `:object`, `:items` or `:reason`. Only a
  clean answer is `:absent`; a timeout, a denial, unparsable output or another
  object is `:unread`. A type the cluster does not serve is `:absent` with
  `:unserved true` only when discovery confirms it, and only for a type named
  as `<plural>.<group>`: kubectl prints "doesn't have a resource type" also
  when the group's discovery failed. Pick the predicate by what the caller
  proceeds on: `present?` to assert a presence, `absent?` to confirm a
  deletion, `(reads/on-state r {:present … :absent … :unread …})`, which
  needs all three branches, to skip an object; `(not (present? r))` is not an
  absence. `object!`, `items!` and `value!` (over `(reads/derived r f)`)
  throw `::kubectl/unread` for an unread result, so it never lands in a
  manifest as data, and `refusal-unless-present`, `refusal-unless-absent` and
  `unread-refusal` give a `:refusal` line per polarity. The reads follow the
  run's pinned kube context and `kubectl/*read-cache*`;
- an object `helm install` must adopt in place, because something else
  created it under a name the chart renders, needs Helm's ownership stamp
  first, or the install aborts on "invalid ownership metadata":
  `gumshoe.helm-ownership` judges an object's `ownership` for a release
  (`:stamped`, `:bare`, `:partial`, `:foreign`), builds one JSON merge patch
  per object (`stamp-plan`, `unstamp-plan`, which throw on an object another
  release owns) and reads the result back with two post-checks of opposite
  polarity: `stamped?` holds only when every listed object was read, exists
  and carries the stamp, `no-stamp-confirmed?` only when every read answered
  and none carries it. `(not (stamped? ..))` is not a strip's post-check,
  because it is true on silence. `gumshoe.steps.helm-ownership/stamp` and
  `unstamp` take `(fn [ctx] -> {:release :release-namespace :objects
  [refs]})` and return the acting parts of a step, each object an optional
  pinned subject, so a casebook composes them with its own list through
  `change/compose`; the books `helm/stamp_ownership.clj` and
  `helm/unstamp_ownership.clj` take `--namespace`, `--release` and repeated
  `--object <type>/<name>` (or `<type>/<namespace>/<name>`) and
  `--cluster-object <type>/<name>`;
- the other half of a handover takes a release's objects out from under
  Helm: deleting a HelmRelease that carries `finalizers.fluxcd.io` and is
  not suspended runs `helm uninstall`, which deletes every object the stored
  manifest claims, also those another controller now applies.
  `tools/flux/runbooks/flux/retire.clj --namespace <ns> --name <name>`
  suspends the HelmRelease, strips that finalizer and deletes it, in that
  order, and leaves the Helm storage for you to drop once its post-checks
  (HelmRelease gone, every claimed object still there with the same uid,
  storage still holding the revisions read) pass. It refuses while a
  claimed object exists that nothing but Helm writes - another writer is a
  server-side apply by a manager other than `helm`/`helm-controller`, or
  only the managers repeated `--writer` names - while a claimed object or the
  storage did not answer, while a Helm action runs, and while an owner that
  is not suspended still renders the HelmRelease. helm-controller skips the
  uninstall of a suspended HelmRelease and adds a stripped finalizer back on
  its next reconcile, so the suspend is what holds on a running controller
  and the strip what holds when none acts on the delete.
  `gumshoe.tools.flux-retire` keeps the plan, its four ordering predicates
  and the payload decoding pure;
- a release that is retired together with everything it deployed is
  uninstalled with `tools/flux/runbooks/flux/uninstall.clj --namespace <ns>
  --name <name>`, the terminal counterpart to `flux/clear-helm-storage`. It
  suspends the Kustomization or ResourceSet whose inventory lists the
  HelmRelease, then the HelmRelease, waiting up to `spec.timeout` for a
  running Helm action to end; deletes the release's workloads, then its
  claims (Helm-stamped ones and those its StatefulSets made from
  `volumeClaimTemplates`, confirmed again separately since their data goes
  with them); runs `helm uninstall --wait`; and deletes whatever Helm
  storage is left, confirming it empty. It never resumes the HelmRelease or
  its owner: both stay suspended until you remove them from their source.
  Every deleting step refuses while the owner or the HelmRelease is not
  suspended, while a Helm action is running and on any read that did not
  answer; the report refuses two owners. The report and every deleting step
  also refuse a release whose Helm storage and objects live in two
  namespaces, as with `spec.targetNamespace`, because `helm uninstall` takes
  one namespace for both and would leave objects behind; nothing is suspended
  by then. Let helm-controller uninstall such a release: delete the
  HelmRelease while it is not suspended, by removing it from its source where
  the owner prunes, or by hand once nothing renders it. Check the release
  namespace afterwards, since helm-controller also skips the uninstall when
  the kubeconfig Secret or the impersonated ServiceAccount is missing, and
  delete the claims made from `volumeClaimTemplates` by hand. With no Helm
  revision left it deletes nothing, so find and delete the objects by hand.
  `--dry-run` prints the plan in that order. A casebook adds its own steps through
  `gumshoe.tools.flux-uninstall/playbook-with` at `:after-suspend`,
  `:after-workloads`, `:after-volumes`, `:after-uninstall` or
  `:after-storage`, or composes `suspension-refusal`, `namespaces-refusal`,
  the `uninstall` fragment and the flux-storage fragments itself. The
  flux-storage delete fragments do not refuse a release of two namespaces, so
  a casebook that runs them before `uninstall` composes the `one-namespace`
  fragment into each of them;
- `tools/flux/runbooks/flux/drift.clj --namespace <ns> --name <name>`
  compares every object of the manifest Helm stored for a HelmRelease with
  its live object over the fields the manifest sets
  (`gumshoe.tools.flux-drift`), and shows `kubectl diff`'s patch beside it.
  It names each object that differs with its fields, and each rendered object
  that is not live. It says `no differences` only when every object was read
  and matches. An object whose read did not answer, or whose kind the cluster
  does not serve, is named as NOT compared and the run fails. It reads the
  release's Ready condition before its Drifted one: a release in
  `Ready=False`/`StateError` ("unable to determine cluster state", for
  example a dry-run the API rejects) reports `Drifted=False` although
  helm-controller compared nothing, so the book names it with Ready's
  message, never says `no differences` for it, and fails when every object
  matches; the picker lists such releases after the drifted ones. A Secret's
  values are never printed;
- the gateway scan's `httproutes` detective judges a route only by the
  `status.parents` entries whose `parentRef` its `spec.parentRefs` still
  declares (`gumshoe.detectives.gateway/declared-parents`, which fills in a
  ref's default group, kind and namespace before comparing). The controller
  keeps the entry of a parentRef the spec has dropped and leaves it
  `Accepted=False` for good, so that entry raises no finding on its own. Each
  declared parent that refuses the route is a critical finding naming it as
  `<name>/<section>`, even when another declared parent accepts, and a route
  no declared parent reports on is a warning;
- a route that reports `Accepted=False`/`NoMatchingParent` on a ListenerSet
  names a section no listener carries, often because an adopted ListenerSet
  kept numbered listeners (`https-0`) while the chart's routes ask for
  `https`; Helm never corrects it, since it patches from the difference
  between revisions. `gumshoe.listener-renames/plan` renames a listener only
  when exactly one listener's name minus a trailing `-<digits>` is the
  missing section and no route attaches to it under its own name; several
  such listeners (`https-0`, `https-1`, one per hostname) or one in use
  refuse the whole plan, and a section with no such listener is left
  missing. The patch is one RFC 6902 JSON patch that tests each old name at
  its index before replacing it, so hostnames, TLS and annotations are never
  re-asserted. Every route type (HTTP, GRPC, TLS, TCP, UDP) is read across all
  namespaces, an unserved type as none and an unanswered one as a refusal.
  `gumshoe.steps.listener-renames/rename` takes `(fn [ctx] -> {:ref <ListenerSet
  ref>})` for a casebook to compose; its post-check waits until every route
  attaching to the ListenerSet reports it Accepted, read only from the
  `status.parents` entries the route's spec still declares
  (`declared-parents`, so a stale entry of a dropped parentRef neither
  holds nor blocks it), the step is skipped as done only when that already
  holds, and a ListenerSet with nothing to rename whose routes are not all
  Accepted, or that no route attaches to, is refused instead of skipped;
- a test proves a refusal with `gumshoe.testing.refusal`, which runs the
  spec through the engine twice against a stubbed cluster: once with one
  read unanswered, where the change must refuse with the reason the test
  names, and once with that read answered, where it must proceed. A test
  that only watches the refusal fire passes for a gate that fires whatever
  the cluster answers. `(refusal/is-polar spec {:target "apps/web" :read
  (refusal/kubectl-get {:type "secrets" :namespace "apps" :name "web-tls"})
  :answer secret-object :cluster [[other-matcher other-answer] …] :refusal
  "<exact reason>"})` judges the change before the confirmation
  (`mutation/prejudge`) and after it (`run-on!` with the confirmation given
  and `flow/change!` stood in for), and reports each judgement that did not
  hold as one sentence naming the polarity, e.g. "while kubectl get secrets
  web-tls --namespace=apps does not answer, the gate must refuse with …, but
  before the confirmation it proceeded". `:refusal` is a string compared
  for equality, a regex or a predicate, never "any refusal"; a
  `:precondition` returning false refuses with `refusal/unmet`, and a
  `:derive`-phase read that did not answer with "could not read what the
  change rests on - …". Every other read the gate makes must be answered
  in `:cluster`: an unanswered command, through `gumshoe.shell`,
  `babashka.process` or `clojure.java.shell`, never starts and fails the
  test naming it. `:answer` takes an object (sent as JSON), a string, a
  process result, `refusal/absent` (an `--ignore-not-found` miss) or
  `(refusal/not-found type name)`. `refusal/polarity` returns the verdicts
  as data, and `:phases [:before]` judges one side only. A `:problems`
  gate is proven with `:refusal` as the vector of every message it must
  print, in order, and `:refusing-answer` as the answer it refuses (a
  rollout not finished) in place of the unanswered read, so the two runs
  differ only in what the read returned;
- a test proves a change fails closed on every read without naming one
  with `(refusal/is-fail-closed spec {:target "apps/web"})`. It judges the
  change before and after the confirmation, through the same engine path
  as `is-polar`, against a cluster answering that nothing exists (every
  `kubectl get` empty; `:cluster` pairs take precedence, and a command
  neither answers, such as `auth can-i`, ssh or `get --raw`, fails naming
  it), where both judgements must refuse. Each distinct command those runs
  made is then answered `refusal/unanswered`, one at a time, and so is each
  single call of a command one judgement made more than once; every
  judgement must still refuse. Proceeding, a skip as already done or a
  throw fails with a sentence naming the read, e.g. "while kubectl … get
  --namespace=apps secrets web-tls … does not answer, the change must still
  refuse, as it does against a cluster answering that nothing exists, but
  before the confirmation it proceeded". A change that does not refuse on
  the empty cluster, or that made no read, fails instead of passing
  vacuously. `refusal/fail-closed` returns the baseline, the silences and
  each sweep's verdicts as data; `:phases [:before]` sweeps one side. The
  stub and both judgements live in `gumshoe.testing.engine`, which the
  refusal and prerequisite helpers share;
- a cluster read no `gumshoe.kubectl` function wraps goes through
  `(kubectl/get-json context "namespaces" "--selector=…")`, nil when the read
  fails, or `get-json-result`, whose `:ok?` tells a failed read from an empty
  one before a gate trusts an absence. Both are strict readers: while a
  `:select` lists candidates, or a subject read, `:derive`, `:refusal`,
  `:precondition` or post-check
  runs, `kubectl/*strict-reads*` is bound and a read
  that did not answer throws `::kubectl/unread`, which a `:select` reports as
  "could not list the … candidates" instead of "nothing to do". A
  `NotFound` answer is not a failure there. `secret-names`, `tls-secrets`,
  `get-raw` and `raw-text` ignore the binding, so a candidate fn that must
  not mistake a failed read for an empty one avoids them;
- Helm's storage is read with `(kubectl/helm-releases context)` across the
  cluster, or with `(kubectl/helm-releases context namespace release)` in
  one storage namespace, selected by `owner=helm,name=<release>` on the
  server. A book that knows where a release is stored uses the namespaced
  form: on a busy cluster the cluster-wide listing can outrun the 30s
  request timeout, and it needs list rights on every namespace's Secrets.
  Both honour `kubectl/*strict-reads*`. Date a revision row with
  `(gumshoe.detectives.helm/changed-at row now)`: the newest of the
  `modifiedAt` and `createdAt` labels and the Secret's `creationTimestamp`,
  ignoring an unreadable value and one more than ten minutes after `now`,
  and nil when none is left. The first value present is not enough, because
  a stale label would age a revision the API server created minutes ago;
  the helm-releases detective and the flux storage books read revisions
  this way, and treat nil as stuck or running respectively. The `:kubectl-can-*` prerequisites
  (`get`, `create`, `update`, `patch`, `delete`, `exec`) always check a right
  across every namespace, so a book whose namespace is known only once it
  reads the cluster leaves that read's resource out of them and asks
  `(kubectl/missing-rights context namespace [[verb resource] …])` in its
  `:refusal` instead, as helm/rollback does for its release Secrets. A
  resource may name the subresource the effect writes through, which RBAC
  authorises apart from its resource: `:kubectl-can-create ["pods/eviction"]`
  for a drain, `:kubectl-can-patch ["deployments/scale"]` for `kubectl
  scale`, `:kubectl-can-update ["namespaces/finalize"]`. A type only some
  clusters serve (a CRD such as the Flux Operator's ResourceSets) goes in
  `:kubectl-can-get-if-served`, `:kubectl-can-patch-if-served` or
  `:kubectl-can-delete-if-served`, which pass when the role may get, patch
  or delete it and also when discovery confirms the cluster does not serve
  it, and fail when discovery does not answer, so a spec naming the CRD
  passes on a cluster without it and still fails on one serving it to a
  role without the right. `gumshoe.testing.prerequisites/undeclared-reads`
  compares the `kubectl get` calls a test run recorded with the get
  permissions a book declares, as flux/retire's test does (a plural and
  its plural.group count as one type, as `touches/same-type?` compares
  them);
- the kubectl checklist a change's code implies derives from one scripted
  run: `(gumshoe.testing.prerequisites/checklist spec {:target … :opts
  …})`, inside a runner such as `(shell/with-runner
  (commands/answering …) …)`, runs the select's `:candidates`, the
  subject reads, `:reads`, `:values`, `:derive`, a `:done` function and
  each post-check once, records every command they start, computes the
  `:effect` over the derived context, and returns the spec's checklist
  (its `:prerequisites` and what its `:touches` needs) with every row it
  does not cover joined in: `:kubectl-can-get` for each type a `kubectl
  get` read, and from the plan (`gumshoe.permissions/plan-prerequisites`)
  `:kubectl-can-patch` for patch, annotate, label, scale (`TYPE/scale`),
  set, rollout restart/pause/resume/undo, cordon, uncordon, taint and a
  `--subresource` patch (`TYPE/status`), `:kubectl-can-delete` for
  delete, `:kubectl-can-create` for a `create` generator (`create secret`,
  `create job`) and drain's `pods/eviction`, `:kubectl-can-update` for
  replace and edit, `:kubectl-can-exec ["pods"]` for exec, and the verb of
  a `create|replace|delete --raw` on its path's type. A spec whose
  declaration names everything gets that declaration back row for row,
  and `undeclared-reads` over the result and the run's commands is empty.
  `(prereqs/derived spec scenario)` returns the parts: `:declared`,
  `:from-reads`, `:from-plan`, `:checklist`, `:missing` (the derived
  `{:key :type}` rows the declaration leaves out, such as a type the spec
  patches and never declared get for), `:exceptions` (the declaration
  without the rows the derivation covers), `:underived` (effects whose
  permissions cannot be told: an apply, create or replace of a manifest,
  whose kinds are not RBAC plurals, a flux, helm, cmctl or cnpg call, a
  plugin effect type), `:commands` and `:plan`, or `:problem` when a read
  did not answer, the pick was refused or the effect read the cluster.
  Hold a book to it with `(is (= [] (:missing (prereqs/derived spec
  scenario))))`; what `:exceptions` keeps is what the hand declaration has
  to name - a type read behind a Helm manifest, the types of an underived
  effect, an `-if-served` type (never made unconditional), tools and
  capabilities. The runtime checklist runs before anything is read, so it
  holds only the rows the spec carries: a book that drops a derived row
  from its declaration builds its `:prerequisites` with this call over a
  scripted run of its own, whose runner answers every command, so nothing
  reaches a cluster;
- a test holds a change's get declarations to its reads with no runner
  and no list: `(prereqs/is-declared spec {:target "apps/web" :cluster
  [[matcher answer] …]})` answers every command itself, lists the
  `:select` candidates, judges the change before the confirmation and
  after it (calling the `:precondition` thunk and attempting each
  post-check once), so it also records the `:recheck`, `:refusal`,
  `:precondition` and pin reads `derived` never makes, against a stub
  answering every other `kubectl get` as an empty cluster. It fails for
  each type read without a get declaration, for a command nothing
  answered, and for a run that made no `kubectl get`. A change that
  refuses early reads less, so pass a vector of scenarios, one per path;
  `:except` names types no static declaration can name, and
  `prereqs/undeclared` and `prereqs/recorded` return the types and the
  commands as data;
- a `namespace/name` target splits with `(kubectl/namespace-name-map
  target)`, which returns the map `{:namespace … :name …}`, so a book
  destructures it by key, `(let [{:keys [namespace name]} …])`. A vector
  binding throws only when the call runs; gumshoe's conformance suite
  refuses one. `split-namespace-name` is its deprecated alias.

A plugin calls `gumshoe.plugin/provide!` once with any of the seams:
announcers, detectives, capabilities, tools, pre- and post-hooks, secrets,
themes, prerequisites, drill-down probes, kinds and fetched edges.
`examples/example/plugin.clj` uses every one. A fetched-edges builder runs
under strict reads, so a read that does not answer is named in the
drill-down as unread and fails the run, never shown as nothing related. An
owner kind no plugin registered is offered as an unsupported kind and is
never read. Hooks and announcers print to
stderr, because a post-hook runs after a scan printed its report on stdout.
A pre-hook sees the run's `:connection` (`{:context :cluster :announce-as}`,
the kube context the run pinned) and `:cluster-access` (`:pinned`,
`:unresolved`, `:unpinned` or `:none`). It fails open by default; registered
as `{:hook f :name :estate/lock :fail-closed? true}` it blocks the book on a
throw, a timeout or any answer but `true` or `{:allow? true}`, and the
BLOCKED banner names it. A book refused that way changed nothing; tell the
operator which hook blocked it rather than looking for a way around it. In the gumshoe repository,
`bb test` runs the unit and conformance suites; the conformance suite
requires that every file parses, and a license header, a namespace
docstring, one harness entry point and a description on every book and
every option, and refuses a vector binding of `namespace-name-map`.

A casebook gates on the same rules with `gumshoe.conformance`. Wire it as a
`verify` task in the casebook's `bb.edn`, as `casebook-example/bb.edn` does,
and run `bb verify` in CI beside the casebook's tests:

```clojure
verify {:doc "Check the casebook's books and libraries"
        :requires ([gumshoe.conformance :as conformance])
        :task (conformance/verify! {:license "0BSD"})}
```

It reads `runbooks`, `playbooks` and `firebooks` as books and `libraries` as
libraries (override with `:books` and `:libraries`, each a list of
directories), prints one line per finding naming the file, and exits 1 when
there is any; a file with an unbalanced form is reported as `unparseable`,
and a vector binding of `namespace-name-map` or `split-namespace-name` as
`destructuring`. It also prints advisories as `note:` lines, which never fail
it: a mutation book whose spec is a literal map without `:recovery` is named
(`conformance/advisories` returns them as data). After the notes it prints
one count line per check, `note: 3 option-order advisories in 3 file(s), not
gating`.
`:license` names the SPDX identifier every file must carry; without it any
identifier passes. A casebook that carries no SPDX headers passes
`:license false`, which omits the header check and keeps every other one, so
a check gumshoe adds later still runs there. `conformance/findings-in` returns the findings as data
instead, for a test or a bespoke report. Loading the plugins does not parse
a book, so a casebook gate without this check passes a book nobody can
run.

The check, and gumshoe's own suite, also load every book that parses, in the one babashka process
the task runs in, with `gumshoe.runbook/*loading*` bound so the harness
hands back the book's config instead of running it. A book naming a
function that does not exist, `reset/action-in-flight?` after a library
dropped it, is reported as `load` with the book and the symbol named, and
nobody has to run the book to find out. The casebook's `libraries` (or the
`:libraries` roots) go on the classpath first; `:load? false` skips the
step. A book's top-level forms other than its harness call still run while
it loads, so they must not act on anything.

The same pass judges every mutation spec a book or library defines, as it
evaluates: what a book hands `mutation/book`, `playbook/book` (each change
step) or `dispatch/book`, and every library var holding a spec, a
`toggle/pair` or a playbook. Each finding is a `spec-contract` line naming
the spec (`gumshoe.steps.nodes/cordon`, `runbooks.flux.reset`,
`… step 7 "▶  Resume the HelmRelease"`) and what it omits: a confirmation
action, whether it is destructive, `:prerequisites`, an `:effect`, or a
post-check without a `:no-verify "why"` reason. A declared `:pin` is called
with a synthetic pick in its own namespace and must return a ref with a
`:type` and a `:name`, in the picked namespace when it has one; a pin that
returns nil there (it reads derived values) is not judged. Every object a
spec declares under `:touches` must be covered by the checklist that runs
it, the playbook's whole checklist for a playbook step: `:kubectl-can-patch`
(or `:kubectl-can-patch-if-served` for a ref marked `:if-served`) names the
type of each `:patch` ref and `:kubectl-can-delete` that of each `:delete`
ref, as the plural or as plural.group (`queues` covers
`queues.rabbitmq.com` and the reverse; another group is another type), and
each one left out is a `spec-contract` line naming the object and the key.
The derived checklist covers a spec gumshoe normalizes, so the line points
at a checklist assembled without it. A book whose spec
merges a library spec inherits its problems, and they are named once,
against the library. A library that cannot be required is a `load` finding.
A casebook that takes a gumshoe release before fixing or annotating its
specs passes `:spec-contract :advise`, which prints these as `note:` lines;
`conformance/report-in` returns `{:findings :advisories}` as data. A
destructive spec with no `:refusal`, `:precondition`, `:subject`,
`:subjects` or `:pin` and no `:no-guard "why"` is a `guard` line: a note by
default, a finding under `:guards :require`, and a failure in gumshoe's own
gate.

The same pass judges every detective a library holds in a var (one, or a
vector of them) and every detective a book hands `detective/book`, its
`:scope` resolved from the registry as the book resolves it when it runs.
A detective whose `:requires`, `:joins`, `:consults` and `:judges` are all
empty, or one of which is not a list of keys (a string `:requires`), is a
`detective` line: `detective/unread?` reads exactly those keys, so such a
check is never marked unread and reports a clean result over evidence
nobody read. A book without `:collect` reads only the keys its detectives'
`:requires` name, so a key it joins, consults or judges that none of them
requires is a `detective` line too: the check is unread on every run. A
library's detective is named once, against the library, however many books
list it. These lines fail the task unless the casebook passes `:detectives
:advise`. A book with `:collect` fills its own keys, which only a run
shows: `conformance/evidence-key-problems` takes the book's detectives and
the evidence its `:collect` returned in a test against stubbed reads, and
returns `{:declared-unprovided [{:detective :key :kind}] :undeclared [key
..]}`, the declared keys the evidence lacks and the read keys no check
declares (pass `{:not-reads #{"scope"}}` for keys filled from the options
rather than read).

A casebook that names its specs gets `gumshoe.verify/fail-closed-findings`
from the same task, without writing the test: no post-check may hold on a
cluster that does not answer, only one declaring `:verifies-absence? true`
may hold on one that answers that nothing exists, and none may hold because
one of its reads went silent. Each entry of `:fail-closed` names a spec and
the scenario that drives it, the map `gumshoe.testing.plan` takes:

```clojure
verify {:doc "Check the casebook's books and libraries"
        :requires ([gumshoe.conformance :as conformance])
        :task (conformance/verify!
               {:license "0BSD"
                :fail-closed [{:spec 'casebook.steps/suspend-cronjob
                               :scenario {:target "shop/nightly"}}
                              {:book "runbooks/flux/reset.clj"
                               :scenario {:target "flux-system/apps"}}]})}
```

`:spec` is a symbol naming a library var that holds a spec, a
`toggle/pair` or a playbook, and every spec it holds is judged. `:book` is a
book file, and the specs it hands the harness builders are judged. `:only`
keeps one spec, by the name its findings give it (`… step 2 "Remove"`), and
`:max-reads` bounds the mixed worlds (6 reads by default). The scenario's
`:target` and `:opts` drive the spec's `:derive` phase. Its reads are answered by
`:answers`, a function of the argv as `gumshoe.testing.commands/answering`
takes it, and by default as a cluster holding every object it reads. An
HTTP request through `gumshoe.http` reads as an unreachable host, so nothing
reaches a cluster or a host. The spec's `:verify` then builds the
post-checks over that context. Each broken rule is a `fail-closed` line
naming the spec and the post-check, and so is an entry that reaches no
post-check: a spec without `:verify`, a refused pick, a `:derive` read that
did not answer, an empty list or a malformed post-check, or a name that
resolves to nothing. These lines always fail the task, since the casebook
asked for them. A post-check that flags an absence without
`:verifies-absence? true` shows up here on the first run, as a
`holds on a cluster that answers that nothing exists` line.

Three source checks read the casebook's books and libraries for mistakes
that otherwise surface only when the code runs, after the operator
confirmed a change. Each prints `note:` lines by default and fails the task
once its option is `:require`; gumshoe's own gate requires all three:

- `context-key` (`:context-keys :require`, `conformance/context-key-problems`):
  a callback (`:refusal`, `:precondition`, `:problems`, `:items`,
  `:announce`, `:effect`, `:verify`, `:done`, `:pin`, `:subjects`) of a spec
  map literal destructures a key the engine does not bind
  (`gumshoe.change/context-keys`) and the spec's `:derive`, `:values`,
  `:reads` and `:recheck` do not declare, so it is always nil. A spec whose
  `:derive` only delegates to a function builds no map literal, and is not
  judged;
- `kube-context` (`:kube-context :require`,
  `conformance/kube-context-problems`): a call to `kubectl/current-context`
  or `kubectl/current-cluster`, a gumshoe.kubectl function handed a literal
  context or nil, or `kubectl` run as a program without `--context`
  (`kubectl config` excepted). Such a book acts on whatever cluster the
  operator's shell points at, whatever `--context` it offers; pass the
  `:context` the change hands its callbacks, or
  `gumshoe.kube-context/current-context` outside a change;
- `arity` (`:arities :require`, `conformance/arity-problems`): a call into a
  gumshoe namespace, by alias or fully qualified, whose argument count
  matches no arity in the loaded var's `:arglists`. Threading macros are
  expanded first, so `(-> context (kubectl/get-all "pods"))` passes. The
  casebook's own functions are not judged.

A casebook that has cleared the notes gates on all three:

```clojure
verify {:doc "Check the casebook's books and libraries"
        :requires ([gumshoe.conformance :as conformance])
        :task (conformance/verify! {:license "0BSD" :context-keys :require
                                    :kube-context :require :arities :require})}
```

`conformance/source-problems` runs the three over a list of files and
returns the findings as data, for a casebook test or a bespoke report.

## Output primitives

A book renders everything it prints on the terminal through
`gumshoe.stdout`, and every mark it draws comes from the active theme
(`gumshoe.theme`), so env.edn `:theme` (or a plugin's theme) restyles every
book at once. The theme names eight outcomes, each with a glyph, a colour
and an optional plain fallback for output without colour:

| Outcome | Meaning | `:default` | `:ascii` |
|---|---|---|---|
| `:success` | a check passed | ✅ | `[OK]` |
| `:failure` | a check failed | ❌ | `[ERROR]` |
| `:finding` | worth the operator's attention | 🔶 | `[WARN]` |
| `:info` | what is being read or probed | ▸ | `>` |
| `:done` | a piece of work is complete | ✅ | `[OK]` |
| `:not-yet` | a piece of work is still to do | ⬜ | `[TODO]` |
| `:in-progress` | waiting for something to finish | ⏳ | `[WAIT]` |
| `:skipped` | deliberately left out | ⏭ | `[SKIP]` |

The surface, all on stderr so a result on stdout stays clean:

- `(stdout/print-section "Title")`, a titled rule;
- `(stdout/line :done "volume migrated")`, a report line for any outcome,
  and `(stdout/item :not-yet "secrets copied")`, the same one level in;
- `(stdout/note "text")` and `(stdout/detail "text")`, plain lines without a
  mark, at the margin and one level in, for prose, hints and hand-laid rows;
- `(stdout/banner :failure "text")`, a full-width banner;
- `(gumshoe.progress/run-steps [{:label … :run (fn [] …)} …])`, a live task
  list of a book's own steps, returning one result per step; `checklist`
  (`[[label thunk] …]`, true when all held), `with-board` with `add!`,
  `run!`, `status!` for phases that are not a static list, and
  `watch-futures!` for parallel tasks;
- `(stdout/print-table [["POD" :pod]] rows)`, an aligned table;
- `(stdout/print-command "kubectl" "get" "pods")`, the echo of a command.

`ok`, `error`, `warn`, `check-ok` and `check-error` print exactly what
`(line :success …)`, `(line :failure …)`, `(line :finding …)`,
`(item :success …)` and `(item :failure …)` print, and `err-println` is
`note`. `gumshoe.render` holds the pure renderers behind them, each taking
a context `(render/context theme color?)` and returning the string, for a
test or a book that composes a line inside another (`(stdout/detail
(render/item (stdout/context) :failure "…"))`). `(theme/glyph :finding)`
gives the bare glyph for a menu label or a heading.

A task list prints each row once, when it settles: `:done`, `:failure`,
`:not-yet` with a reason when the step could not read its answer (or never
started), or `:finding` for a best-effort post-check that could not confirm.
On a terminal one line below the rows repaints, a spinner and what is still
in flight, cut to the terminal's width; rows print in the order they were
added, so a row settling behind a running one waits for it. A step is `:done` only on `true`, a truthy non-map value, or
`{:ok? true}`: a throw, `nil`, `{:unread? true}` or a map without `:ok?`
never is. What a step prints on stderr is printed under its row, and
`(progress/status! "12 of 48 reads")` replaces the live line's text while
the step runs.
Mutation books, playbooks and firebooks render their post-checks this way:
each check is a row (`verified: …` once it holds), its wait line is the
live line's text while it polls, and a failed check's reason is a plain line under it. Off a
terminal, under a non-empty `NO_COLOR` or `--no-color`, every row prints once when it
settles, with no cursor movement and no colour, so a log or an agent reading
stderr gets plain lines.

Conformance names an outcome glyph written by hand inside a printed string
(`println`, `str`, `format`, `err-println` or a `gumshoe.stdout` printer) as
a `glyph` line, with the line of the call: a note by default, a finding
under `:glyphs :require`, and a failure in gumshoe's own gate. The theme
namespace and files below a `tests` directory are exempt; severities (🔥),
drill-down markers and decoration in headings (📋, 🔍) are not outcomes.
