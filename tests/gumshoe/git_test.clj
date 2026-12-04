;; SPDX-FileCopyrightText: The gumshoe Authors
;; SPDX-License-Identifier: 0BSD

(ns gumshoe.git-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [gumshoe.effect :as effect]
            [gumshoe.git :as git]
            [gumshoe.shell :as shell]
            [gumshoe.testing.commands :as commands]))

;; Other tests reset gumshoe.effect's registry, so every test here registers
;; the types again.
(use-fixtures :each (fn [t] (git/register-effect-types!) (t)))

;; ---------------------------------------------------------------------------
;; porcelain paths

(def ^:private fixture
  (str/join "\n" [" M tenants/a/values.yaml"
                  "R  tenants/old/kustomization.yaml -> tenants/b/kustomization.yaml"
                  "?? \"tenants/c/my values.yaml\""
                  " M tenants/abc/values.yaml"
                  "?? tenants/d/"
                  " M README.md"
                  ""]))

(deftest a-fixture-status-collides-exactly-on-the-written-paths
  (is (= ["tenants/a/values.yaml" "tenants/b/kustomization.yaml"
          "tenants/c/my values.yaml" "tenants/d/"]
         (git/collisions fixture ["tenants/a" "tenants/b/kustomization.yaml"
                                  "tenants/c/my values.yaml" "tenants/d/values.yaml"]))))

(deftest a-prefix-of-another-path-is-no-collision
  (is (= [] (git/collisions " M tenants/abc/values.yaml\n" ["tenants/a"])))
  (is (= [] (git/collisions " M tenants/a\n" ["tenants/abc"])))
  (is (= ["tenants/a/"] (git/collisions "?? tenants/a/\n" ["tenants/a/values.yaml"])))
  (is (= ["tenants/a/x"] (git/collisions " M tenants/a/x\n" ["tenants/a/"]))))

(deftest an-unreadable-status-is-nil-never-empty
  (is (nil? (git/dirty-paths nil)))
  (is (nil? (git/collisions nil ["tenants/a"])))
  (is (= [] (git/dirty-paths "")))
  (is (= [] (git/collisions "" ["tenants/a"])))
  (is (= 1 (count (git/collision-problems nil ["tenants/a"]))))
  (is (= [] (git/collision-problems "" ["tenants/a"])))
  (is (str/includes? (first (git/collision-problems fixture ["README.md"])) "README.md")))

(deftest a-rename-names-both-paths-and-exists-as-the-second
  (is (= "new.txt" (git/porcelain-path "R  old.txt -> new.txt")))
  (is (= "c d.txt" (git/porcelain-path "R  \"a b.txt\" -> \"c d.txt\"")))
  (is (= "plain" (git/porcelain-path "R  \"x -> y\" -> plain")))
  (is (= "copy" (git/porcelain-path "C  orig -> copy")))
  (is (= {:status "RM" :path "new" :from "old"} (git/porcelain-entry "RM old -> new")))
  (is (= ["old" "new"] (git/dirty-paths "R  old -> new\n"))))

(deftest quoted-paths-are-unquoted
  (is (= "my values.yaml" (git/porcelain-path "?? \"my values.yaml\"")))
  (is (= "ü.txt" (git/porcelain-path " M \"\\303\\274.txt\"")))
  (is (= "tab\tz" (git/porcelain-path " M \"tab\\tz\"")))
  (is (= "q\"uote\\back" (git/porcelain-path " M \"q\\\"uote\\\\back\"")))
  (is (= "a -> b" (git/porcelain-path "?? a -> b")) "only a rename line splits on the arrow")
  (is (nil? (git/porcelain-path "?? ")))
  (is (nil? (git/porcelain-path nil))))

;; ---------------------------------------------------------------------------
;; canonical repository

(deftest the-forms-of-one-remote-compare-equal
  (let [forms ["git@github.com:metio/gumshoe.git"
               "git@github.com:metio/gumshoe"
               "ssh://git@github.com/metio/gumshoe.git"
               "ssh://git@github.com:22/metio/gumshoe"
               "https://github.com/metio/gumshoe"
               "https://github.com/metio/gumshoe.git"
               "https://user@GitHub.com/metio/gumshoe.git/"
               "git://github.com/metio/gumshoe.git"]]
    (doseq [f forms]
      (is (= "github.com/metio/gumshoe" (git/normalize-remote f)) f)
      (is (git/same-repository? (first forms) f) f))))

(deftest a-different-or-unnamed-remote-is-not-the-repository
  (is (not (git/same-repository? "git@github.com:metio/gumshoe.git" "git@github.com:metio/gumshoe-fork.git")))
  (is (not (git/same-repository? "git@github.com:metio/gumshoe.git" "git@gitlab.com:metio/gumshoe.git")))
  (is (not (git/same-repository? nil nil)))
  (is (nil? (git/normalize-remote "/srv/repos/gumshoe")))
  (is (nil? (git/normalize-remote "  "))))

(deftest a-wrong-or-unreadable-remote-refuses
  (let [base {:label "deployments" :dir "/w" :expected "git@example.org:org/deployments.git"}]
    (is (= [] (git/canonical-problems (assoc base :actual "https://example.org/org/deployments"))))
    (is (str/includes? (first (git/canonical-problems (assoc base :actual "https://example.org/org/other")))
                       "not of"))
    (is (= 1 (count (git/canonical-problems (assoc base :actual nil)))))))

;; ---------------------------------------------------------------------------
;; ahead of upstream

(deftest ahead-or-unknown-refuses
  (is (= [] (git/ahead-problems {:label "x" :dir "/w" :ahead 0})))
  (is (str/includes? (first (git/ahead-problems {:label "x" :dir "/w" :ahead 2})) "2 commit(s)"))
  (is (= 1 (count (git/ahead-problems {:label "x" :dir "/w" :ahead nil})))))

;; ---------------------------------------------------------------------------
;; collection, scripted

(deftest readers-run-git-in-the-checkout-and-keep-nil-apart
  (let [seen (atom [])
        runner (commands/answering
                (fn [& argv]
                  (swap! seen conj (vec argv))
                  (case (vec (drop 3 argv))
                    ["status" "--porcelain"] {:exit 0 :out ""}
                    ["remote" "get-url" "origin"] {:exit 0 :out "git@example.org:org/repo.git\n"}
                    ["rev-list" "--count" "@{upstream}..HEAD"] {:exit 128 :out "" :err "fatal: no upstream configured"}
                    {:exit 1 :out ""})))]
    (shell/with-runner runner
      (is (= "" (git/status "/w")))
      (is (= "git@example.org:org/repo.git" (git/remote-url "/w")))
      (is (nil? (git/ahead-count "/w")))
      (is (nil? (git/remote-url "/w" "upstream")))
      (is (= ["could not tell w"] (map #(subs % 0 16)
                                       (git/checkout-problems {:dir "/w" :writes ["a"]
                                                               :expected "https://example.org/org/repo"})))
          "only the unknown upstream is a problem")
      (is (= ["could not tell w"]
             (map #(subs % 0 16) (git/checkout-problems {:dir "/w" :writes ["a"]})))))
    (is (every? #(= ["git" "-C" "/w"] (subvec % 0 3)) @seen)))
  (shell/with-runner (commands/answering (fn [& _] {:exit 128 :out "" :err "not a git repository"}))
    (is (nil? (git/status "/w")))
    (is (= 3 (count (git/checkout-problems {:dir "/w" :writes ["a"] :expected "git@h:o/r"}))))))

;; ---------------------------------------------------------------------------
;; effects

(deftest the-effects-preview-what-they-run
  (is (= "git -C /w pull --ff-only" (effect/describe [:git-pull "/w"])))
  (is (= "git -C /w add -- a 'b c' && git -C /w commit -m 'add tenant x' -- a 'b c' && git -C /w push"
         (effect/describe [:git-commit-push "/w" "add tenant x" ["a" "b c"]])))
  (doseq [op [:git-pull :git-commit-push]]
    (is (false? (:destructive? (effect/effect-type op))))
    (is (= [] ((:touches (effect/effect-type op)) nil)))))

(deftest the-effects-run-pull-ff-only-and-stage-only-the-named-paths
  (let [seen (atom [])
        runner (commands/answering (fn [& argv] (swap! seen conj (vec argv)) {:exit 0 :out ""}))]
    (shell/with-runner runner
      (is (true? (effect/run! [[:git-pull "/w"] [:git-commit-push "/w" "msg" ["a" "b"]]]))))
    (is (= [["git" "-C" "/w" "pull" "--ff-only"]
            ["git" "-C" "/w" "add" "--" "a" "b"]
            ["git" "-C" "/w" "commit" "-m" "msg" "--" "a" "b"]
            ["git" "-C" "/w" "push"]]
           @seen)))
  (testing "a failed step stops the rest, and no paths commits nothing"
    (let [seen (atom [])
          runner (commands/answering (fn [& argv]
                                       (swap! seen conj (vec argv))
                                       {:exit (if (some #{"commit"} argv) 1 0) :out ""}))]
      (shell/with-runner runner
        (is (false? ((:perform (effect/effect-type :git-commit-push)) ["/w" "msg" ["a"]])))
        (is (false? ((:perform (effect/effect-type :git-commit-push)) ["/w" "msg" []]))))
      (is (= 2 (count @seen))))))

;; ---------------------------------------------------------------------------
;; against a real repository, when git is installed

(defn- sh!
  [dir & args]
  (let [{:keys [exit err]} (apply shell/execute "git" "-c" "user.name=t" "-c" "user.email=t@example.org"
                                  "-c" "init.defaultBranch=main" "-C" (str dir) args)]
    (when-not (zero? exit) (throw (ex-info (str "git " (str/join " " args) ": " err) {})))))

(deftest a-real-checkout-reads-as-the-fixtures-do
  (if-not (fs/which "git")
    (is true "git is not installed; the scripted tests cover the readers")
    (let [tmp (fs/create-temp-dir {:prefix "gumshoe-git-test"})
          origin (fs/path tmp "origin.git")
          work (fs/path tmp "work")]
      (try
        (sh! tmp "init" "-q" "--bare" (str origin))
        (sh! tmp "clone" "-q" (str origin) (str work))
        (spit (str (fs/path work "a b.txt")) "a\n")
        (fs/create-dirs (fs/path work "tenants" "abc"))
        (spit (str (fs/path work "tenants" "abc" "values.yaml")) "v\n")
        (sh! work "add" ".")
        (sh! work "commit" "-qm" "init")
        (sh! work "push" "-q" "origin" "HEAD")
        (sh! work "branch" "-q" "--set-upstream-to=origin/main")
        (is (= 0 (git/ahead-count work)))
        (is (= "" (git/status work)))
        (sh! work "mv" "a b.txt" "c d.txt")
        (spit (str (fs/path work "tenants" "abc" "values.yaml")) "w\n")
        (is (= ["a b.txt" "c d.txt" "tenants/abc/values.yaml"] (sort (git/dirty-paths (git/status work)))))
        (is (= ["c d.txt"] (git/collisions (git/status work) ["c d.txt" "tenants/a"])))
        (is (= (str origin) (git/remote-url work)))
        (is (not (git/same-repository? (str origin) (git/remote-url work))) "a local path names no host")
        (sh! work "commit" "-qm" "rename")
        (is (= 1 (git/ahead-count work)))
        (finally (fs/delete-tree tmp))))))
