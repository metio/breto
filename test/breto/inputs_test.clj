;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.inputs-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.env :as env]
            [breto.inputs :as inputs]
            [breto.project :as project]
            [breto.run :as run]
            [breto.support :as s :refer [path]]
            [briko.fs :as bfs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private config {:env-dir nil})

(defn- cfg [] (assoc config :env-dir (path "envs")))

(defn- write! [dir file text]
  (fs/create-dirs (path dir))
  (spit (path dir file) text))

(defn- age!
  "Gives `file` a modification time `seconds` from now."
  [file seconds]
  (fs/set-last-modified-time file (java.nio.file.attribute.FileTime/from
                                   (.plusSeconds (java.time.Instant/now) seconds))))

(defn- current
  "The inputs of the project in `dir`, with `group-files` as the group files it
  draws on."
  [dir & group-files]
  (inputs/of-project {:dir (path dir) :files (into (project/files (path dir)) group-files)}))

(defn- stale?
  "Whether the sh condition of `recorded`, run by a real shell, finds the
  project changed."
  [recorded stamp]
  (= 0 (:exit @(process/process {:out :string :err :string}
                                "sh" "-c" (str "if " (inputs/stale-test recorded stamp) "; then exit 0; else exit 1; fi")))))

(deftest both-project-files-are-inputs-whether-they-exist-or-not
  (testing "only the shared file"
    (write! "a" ".breto.edn" "{}")
    (is (= {:present [(path "a" ".breto.edn")] :absent [(path "a" ".breto.local.edn")]} (current "a"))))
  (testing "only the local file"
    (write! "b" ".breto.local.edn" "{}")
    (is (= {:present [(path "b" ".breto.local.edn")] :absent [(path "b" ".breto.edn")]} (current "b"))))
  (testing "both, shared first"
    (write! "c" ".breto.edn" "{}")
    (write! "c" ".breto.local.edn" "{}")
    (is (= {:present [(path "c" ".breto.edn") (path "c" ".breto.local.edn")] :absent []} (current "c"))))
  (testing "group files follow, once each"
    (write! "c" "group.edn" "{}")
    (is (= [(path "c" ".breto.edn") (path "c" ".breto.local.edn") (path "c" "group.edn")]
           (:present (current "c" (path "c" "group.edn") (path "c" "group.edn")))))))

(deftest the-digest-follows-every-input
  (write! "app" ".breto.edn" "{:packages [\"a\"]}")
  (write! "app" "group.edn" "{:members []}")
  (let [recorded (current "app" (path "app" "group.edn"))
        before (inputs/digest recorded)
        unchanged? #(= before (inputs/digest recorded))]
    (testing "rewriting the same content changes nothing"
      (write! "app" ".breto.edn" "{:packages [\"a\"]}")
      (is (unchanged?)))
    (testing "the shared file"
      (write! "app" ".breto.edn" "{:packages [\"b\"]}")
      (is (not (unchanged?)))
      (write! "app" ".breto.edn" "{:packages [\"a\"]}")
      (is (unchanged?)))
    (testing "the local file appearing and going again"
      (write! "app" ".breto.local.edn" "{}")
      (is (not (unchanged?)))
      (fs/delete (path "app" ".breto.local.edn"))
      (is (unchanged?)))
    (testing "a group file"
      (write! "app" "group.edn" "{:members [\"x\"]}")
      (is (not (unchanged?)))
      (write! "app" "group.edn" "{:members []}")
      (is (unchanged?)))
    (testing "the shared file going"
      (fs/delete (path "app" ".breto.edn"))
      (is (not (unchanged?))))))

(deftest the-digest-tells-the-two-project-files-apart
  (write! "one" ".breto.edn" "{}")
  (write! "two" ".breto.local.edn" "{}")
  (is (not= (inputs/digest (current "one")) (inputs/digest (current "two")))))

(deftest the-digest-frames-each-input
  (testing "contents holding the separator another layout would use stay apart"
    (write! "x" ".breto.edn" (str "a" (char 0) "absent"))
    (write! "y" ".breto.edn" "a")
    (is (not= (inputs/digest {:present [(path "x" ".breto.edn")] :absent []})
              (inputs/digest {:present [(path "y" ".breto.edn")] :absent []}))))
  (testing "a path and contents are not read as another split"
    (write! "z" "ab" "c")
    (write! "z" "a" "bc")
    (is (not= (inputs/digest {:present [(path "z" "ab")] :absent []})
              (inputs/digest {:present [(path "z" "a")] :absent []}))))
  (testing "an empty file is told apart from an absent one"
    (write! "e" ".breto.edn" "")
    (let [inputs {:present [(path "e" ".breto.edn")] :absent []}
          empty-digest (inputs/digest inputs)]
      (fs/delete (path "e" ".breto.edn"))
      (is (not= empty-digest (inputs/digest inputs)))))
  (testing "the digest is the framed SHA-256 of tags, paths and contents"
    (write! "f" ".breto.edn" "{}")
    (let [p (str (path "f" ".breto.edn"))
          q (str (path "f" ".breto.local.edn"))
          framed (fn [parts]
                   (let [out (java.io.ByteArrayOutputStream.)]
                     (doseq [^String part parts
                             :let [bs (.getBytes part "UTF-8")]]
                       (.write out (.array (.putLong (java.nio.ByteBuffer/allocate 8) (alength bs))))
                       (.write out bs))
                     (.formatHex (java.util.HexFormat/of)
                                 (.digest (java.security.MessageDigest/getInstance "SHA-256") (.toByteArray out)))))]
      (is (= (framed ["present" p "{}" "absent" q])
             (inputs/digest {:present [p] :absent [q]}))))))

(deftest a-file-that-cannot-be-hashed-leaves-the-project-stale
  (write! "u" ".breto.edn" "{}")
  (let [file (path "u" ".breto.edn")
        recorded (current "u")
        c (cfg)]
    (inputs/stamp! c (path "u") (inputs/loaded recorded))
    (is (inputs/fresh? c (path "u") recorded))
    (fs/set-posix-file-permissions file "---------")
    (try
      (if (fs/readable? file)
        (do (println "SKIPPED a-file-that-cannot-be-hashed-leaves-the-project-stale: a mode 000 file stays readable here (root?)")
            (is true))
        (do
          (testing "the digest is unknown, not an error"
            (is (nil? (inputs/digest recorded))))
          (testing "the stamp no longer matches"
            (is (not (inputs/fresh? c (path "u") recorded))))
          (testing "no stamp is written from inputs read while the file was unreadable"
            (fs/delete (inputs/stamp-path c (path "u")))
            (is (nil? (inputs/stamp! c (path "u") (inputs/loaded recorded))))
            (is (not (fs/exists? (inputs/stamp-path c (path "u"))))))
          (testing "nor once it is readable again, from that load"
            (let [loaded-while-unreadable (inputs/loaded recorded)]
              (fs/set-posix-file-permissions file "rw-------")
              (is (nil? (inputs/stamp! c (path "u") loaded-while-unreadable)))
              (is (some? (inputs/stamp! c (path "u") (inputs/loaded recorded))))
              (is (inputs/fresh? c (path "u") recorded))))))
      (finally
        (fs/set-posix-file-permissions file "rw-------")))))

(deftest the-stamp-records-the-inputs
  (write! "app" ".breto.edn" "{}")
  (let [recorded (current "app")
        c (cfg)]
    (testing "no stamp is not fresh"
      (is (not (inputs/fresh? c (path "app") recorded))))
    (inputs/stamp! c (path "app") recorded)
    (is (inputs/fresh? c (path "app") recorded))
    (testing "no staged file stays behind"
      (is (not (fs/exists? (fs/path (env/env-dir c (path "app")) ".stamp.breto")))))
    (doseq [[what change undo] [["the shared file" #(write! "app" ".breto.edn" "{:x 1}") #(write! "app" ".breto.edn" "{}")]
                                ["the local file" #(write! "app" ".breto.local.edn" "{}") #(fs/delete (path "app" ".breto.local.edn"))]]]
      (testing what
        (change)
        (is (not (inputs/fresh? c (path "app") recorded)))
        (undo)
        (is (inputs/fresh? c (path "app") recorded))))
    (testing "touching renews the time and keeps the digest"
      (age! (inputs/stamp-path c (path "app")) -100)
      (inputs/touch! c (path "app") recorded (inputs/mtimes recorded))
      (is (inputs/fresh? c (path "app") recorded))
      (is (< (- (System/currentTimeMillis)
                (.toMillis (fs/last-modified-time (inputs/stamp-path c (path "app")))))
             60000)))))

(deftest the-shell-test-treats-both-project-files-alike
  (doseq [[recorded-file other-file] [[".breto.edn" ".breto.local.edn"] [".breto.local.edn" ".breto.edn"]]]
    (testing (str "linked from " recorded-file)
      (let [dir (str "p" (hash recorded-file))
            _ (write! dir recorded-file "{}")
            recorded (current dir)
            stamp (path dir "stamp")
            settled! (fn [] (spit stamp "x") (age! stamp 0) (age! (path dir recorded-file) -100)
                       (inputs/mark! stamp (current dir)))]
        (settled!)
        (testing "nothing happened"
          (is (not (stale? recorded stamp))))
        (testing "it was edited"
          (age! (path dir recorded-file) 100)
          (is (stale? recorded stamp))
          (settled!))
        (testing "it went away"
          (fs/delete (path dir recorded-file))
          (is (stale? recorded stamp))
          (write! dir recorded-file "{}")
          (settled!))
        (testing "the other file appeared, however old"
          (write! dir other-file "{}")
          (age! (path dir other-file) -100)
          (is (stale? recorded stamp))
          (fs/delete (path dir other-file)))
        (testing "the stamp is missing"
          (fs/delete stamp)
          (is (stale? recorded stamp)))))))

(deftest the-shell-test-watches-group-files
  (write! "app" ".breto.edn" "{}")
  (write! "shared" "@g.edn" "{}")
  (let [recorded (current "app" (path "shared" "@g.edn"))
        stamp (path "app" "stamp")]
    (spit stamp "x")
    (age! (path "app" ".breto.edn") -100)
    (age! (path "shared" "@g.edn") -100)
    (inputs/mark! stamp recorded)
    (is (not (stale? recorded stamp)))
    (age! (path "shared" "@g.edn") 100)
    (is (stale? recorded stamp))
    (age! (path "shared" "@g.edn") -100)
    (fs/delete (path "shared" "@g.edn"))
    (is (stale? recorded stamp))))

(deftest the-shell-test-reads-awkward-paths-literally
  (let [dir "it's $HOME `x` a b"]
    (write! dir ".breto.edn" "{}")
    (let [recorded (current dir)
          stamp (path dir "stamp")]
      (spit stamp "x")
      (age! (path dir ".breto.edn") -100)
      (inputs/mark! stamp recorded)
      (is (not (stale? recorded stamp)))
      (age! (path dir ".breto.edn") 100)
      (is (stale? recorded stamp)))))

(defn- wrapper-world
  "A tool script for project `app` beside a fake breto recording its arguments,
  with the test condition `test`. Returns a function running the script."
  [test]
  (write! "app" ".breto.edn" "{}")
  (write! "fake" "breto" (str "#!/bin/sh\nfor a in \"$@\"; do echo \"breto:$a\"; done\nexit 9\n"))
  (fs/set-posix-file-permissions (path "fake" "breto") "rwxr-xr-x")
  (write! "t" "tool" "#!/bin/sh\necho \"linked=[${BRETO_LINKED-unset}]\"\nfor a in \"$@\"; do echo \"tool:$a\"; done\nexit 4\n")
  (fs/set-posix-file-permissions (path "t" "tool") "rwxr-xr-x")
  (write! "b" "tool" (run/tool-wrapper (path "app") "tool" (path "t" "tool") test))
  (fs/set-posix-file-permissions (path "b" "tool") "rwxr-xr-x")
  (fn [env & args]
    @(apply process/process {:out :string :err :string
                             :extra-env (merge {"PATH" (str (path "fake") ":/usr/bin:/bin")} env)}
            (path "b" "tool") args)))

(deftest a-tool-script-runs-the-tool-directly-while-nothing-changed
  (let [run! (wrapper-world "false")
        {:keys [out exit]} (run! {} "--flag" "two words")]
    (is (= 4 exit))
    (is (= ["linked=[unset]" "tool:--flag" "tool:two words"] (str/split-lines out)))))

(deftest a-tool-script-hands-over-to-breto-when-something-changed
  (let [run! (wrapper-world "true")
        {:keys [out exit]} (run! {} "--flag" "two words")]
    (is (= 9 exit))
    (is (= ["breto:exec" "breto:--dir" (str "breto:" (path "app")) "breto:tool" "breto:--flag" "breto:two words"]
           (str/split-lines out)))))

(deftest a-tool-script-started-by-breto-does-not-ask-again
  (let [run! (wrapper-world "true")
        {:keys [out exit]} (run! {"BRETO_LINKED" "1"} "x")]
    (is (= 4 exit))
    (testing "and the tool does not inherit the marker"
      (is (= ["linked=[unset]" "tool:x"] (str/split-lines out))))))

(deftest an-edit-after-loading-leaves-the-stamp-stale
  (write! "app" ".breto.edn" "{}")
  (let [c (cfg)
        snapshot (inputs/loaded (current "app"))]
    (write! "app" ".breto.edn" "{:packages [\"go\"]}")
    (is (nil? (inputs/stamp! c (path "app") snapshot)) "links made from the old content get no stamp")
    (is (not (inputs/fresh? c (path "app") (current "app"))))
    (testing "unchanged files are stamped with what was loaded"
      (let [snapshot (inputs/loaded (current "app"))]
        (is (some? (inputs/stamp! c (path "app") snapshot)))
        (is (inputs/fresh? c (path "app") (current "app")))))))

(deftest links-made-from-an-old-load-remove-the-stamp-another-run-wrote
  (write! "app" ".breto.edn" "{}")
  (let [c (cfg)
        old (inputs/loaded (current "app"))]
    (write! "app" ".breto.edn" "{:packages [\"go\"]}")
    (is (some? (inputs/stamp! c (path "app") (inputs/loaded (current "app")))) "another run links the new content")
    (is (nil? (inputs/stamp! c (path "app") old)) "this run then replaces those links with the old content")
    (is (not (fs/exists? (inputs/stamp-path c (path "app")))))
    (is (not (inputs/fresh? c (path "app") (current "app"))))))

(deftest the-shell-test-sees-a-file-replaced-by-an-older-one
  (write! "old" ".breto.edn" "{}")
  (let [recorded (current "old")
        stamp (path "old" "stamp")]
    (spit stamp "x")
    (age! (path "old" ".breto.edn") -100)
    (inputs/mark! stamp recorded)
    (is (not (stale? recorded stamp)))
    (write! "old" ".breto.edn" "{:packages [\"go\"]}")
    (age! (path "old" ".breto.edn") -200)
    (is (stale? recorded stamp) "an older modification time than the stamped one counts as a change")))

(deftest an-edit-after-the-stamp-is-written-is-seen-by-the-shell-test
  (doseq [[what load] [["inputs with the digest of their load" inputs/loaded]
                       ["inputs without a digest" identity]]]
    (testing what
      (write! "app" ".breto.edn" "{}")
      (age! (path "app" ".breto.edn") -100)
      (let [c (cfg)
            recorded (current "app")
            stamp (inputs/stamp-path c (path "app"))
            atomic bfs/atomic-write!
            written (with-redefs [bfs/atomic-write! (fn [& args]
                                                      (let [result (apply atomic args)]
                                                        (write! "app" ".breto.edn" "{:packages [\"go\"]}")
                                                        (age! (path "app" ".breto.edn") 100)
                                                        result))]
                      (inputs/stamp! c (path "app") (load recorded)))]
        (is (= (str stamp) written))
        (is (not (inputs/fresh? c (path "app") recorded)))
        (is (stale? recorded stamp))))))

(deftest touching-marks-the-times-taken-before-the-content-was-compared
  (write! "app" ".breto.edn" "{}")
  (age! (path "app" ".breto.edn") -100)
  (let [c (cfg)
        recorded (current "app")
        stamp (inputs/stamp-path c (path "app"))]
    (inputs/stamp! c (path "app") recorded)
    (let [times (inputs/mtimes recorded)]
      (is (inputs/fresh? c (path "app") recorded))
      (inputs/touch! c (path "app") recorded times)
      (is (not (stale? recorded stamp)))
      (write! "app" ".breto.edn" "{:packages [\"go\"]}")
      (age! (path "app" ".breto.edn") 100)
      (inputs/touch! c (path "app") recorded times)
      (is (stale? recorded stamp)))))

(deftest a-present-file-missing-when-the-times-are-taken-leaves-no-stamp
  (write! "app" ".breto.edn" "{}")
  (let [c (cfg)
        recorded (current "app")
        stamp (inputs/stamp-path c (path "app"))]
    (is (some? (inputs/stamp! c (path "app") recorded)))
    (testing "even when it is back before the digest"
      (with-redefs [inputs/mtimes (constantly nil)]
        (is (nil? (inputs/stamp! c (path "app") recorded))))
      (is (not (fs/exists? stamp))))
    (fs/delete (path "app" ".breto.edn"))
    (is (nil? (inputs/mtimes recorded)))))
