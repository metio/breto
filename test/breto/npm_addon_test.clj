;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.npm-addon-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.npm :as npm]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- fake-npm
  "An npm command that writes a package-lock.json and installs the package
  it is given beside re2 at the version the file `re2-version` holds."
  []
  (str "#!/bin/sh\n"
       "echo \"$*\" >> " (path "npm.log") "\n"
       "while [ $# -gt 0 ]; do\n"
       "  case \"$1\" in\n"
       "    --prefix) prefix=$2; shift ;;\n"
       "    --before|--registry|--userconfig|--globalconfig|--cache) shift ;;\n"
       "    -*) ;;\n"
       "    *) spec=$1 ;;\n"
       "  esac\n"
       "  shift\n"
       "done\n"
       "name=${spec%@*}\n"
       "printf '%s\\n' \"$spec\" > \"$prefix/package-lock.json\"\n"
       "mkdir -p \"$prefix/node_modules/$name\" \"$prefix/node_modules/.bin\" \"$prefix/node_modules/re2\"\n"
       "printf '{\"version\":\"%s\"}' \"$(cat " (path "re2-version") ")\" > \"$prefix/node_modules/re2/package.json\"\n"
       "printf '#!/bin/sh\\necho %s\\n' \"$name\" > \"$prefix/node_modules/$name/cli.js\"\n"
       "ln -s \"../$name/cli.js\" \"$prefix/node_modules/.bin/$name\"\n"))

(defn- fake-node
  "A node that answers the modes of breto's addon program: the target the
  file `target` holds, an unpack that copies, and a load that fails for an
  addon holding the word foreign."
  []
  (str "#!/bin/sh\n"
       "echo \"$3 $4\" >> " (path "node.log") "\n"
       "case \"$3\" in\n"
       "  target) cat " (path "target") " ;;\n"
       "  unpack) cp \"$5\" \"$6\" ;;\n"
       "  load) if grep -q foreign \"$4\"; then echo 'wrong ELF class' >&2; exit 1; fi ;;\n"
       "  *) exit 2 ;;\n"
       "esac\n"))

(defn- node-tarball!
  "A release of node holding npm and node in a top-level directory."
  []
  (let [src (path "src" "release")
        out (path "assets" "node.tar.gz")]
    (fs/create-dirs src)
    (fs/create-dirs (fs/parent out))
    (doseq [[name content] {"npm" (fake-npm) "node" (fake-node)}]
      (spit (str (fs/path src name)) content)
      (fs/set-posix-file-permissions (fs/path src name) "rwxr-xr-x"))
    (process/shell "tar" "--create" "--gzip" "--file" (str out) "--directory" (str (fs/parent src)) "release")
    (fs/delete-tree (path "src"))
    out))

(def ^:private addon-url "https://github.com/uhop/node-re2/releases/download/1.27.2/darwin-arm64-137.br")

(defn- pin
  "The pin of the re2 addon for the target darwin-arm64-137 with `hash`."
  [hash]
  {"re2" {:version "1.27.2"
          :url "https://github.com/uhop/node-re2/releases/download/{version}/{target}.br"
          :file "build/Release/re2.node"
          :sha256 {"darwin-arm64-137" hash "linux-x64-137" (apply str (repeat 64 "a"))}}})

(defn- world
  "Defines node and renovate with the re2 addon pinned to the asset holding
  `addon`, and returns the io serving them."
  [addon]
  (spit (path "re2-version") "1.27.2")
  (spit (path "target") "darwin-arm64-137\n")
  (let [asset (s/file! "darwin-arm64-137.br" addon)]
    (s/define! "node" {:source {:github "nodejs/node"} :asset "node.tar.gz" :strip 1 :layout :tree
                       :bins {"npm" "npm" "node" "node"} :verify false})
    (s/define! "renovate" {:source {:npm "renovate" :addons (pin (s/sha256 asset))}})
    (s/fake-io {"https://github.com/nodejs/node/releases/download/v1.0.0/node.tar.gz" (node-tarball!)
                addon-url asset}
               {"https://github.com/nodejs/node/releases/latest" "{\"tag_name\":\"v1.0.0\"}"
                "https://registry.npmjs.org/renovate/latest" "{\"version\":\"44.264.1\"}"}
               (atom []))))

(defn- installed-addon []
  (path "store" "renovate" "44.264.1" "node_modules" "re2" "build" "Release" "re2.node"))

(defn- node-modes []
  (map #(first (str/split % #" ")) (str/split-lines (slurp (path "node.log")))))

(deftest a-pinned-addon-is-placed-into-the-package-npm-installed
  (let [io (world "addon")
        {:keys [code out]} (s/breto! {} ["install" "node" "renovate"] {:io io})]
    (is (= 0 code) out)
    (is (= "addon" (slurp (installed-addon))))
    (testing "node names the target, unpacks the verified download and loads the addon"
      (is (= ["target" "unpack" "load"] (node-modes)))
      (is (str/includes? (slurp (path "node.log")) (str "load " (fs/real-path (path "store")))))
      (is (str/includes? (slurp (path "node.log")) "unpack br\n")))
    (testing "npm still runs no install scripts"
      (is (str/includes? (slurp (path "npm.log")) "--ignore-scripts")))
    (is (= {"re2" {:version "1.27.2" :target "darwin-arm64-137" :sha256 (s/sha256 (path "files" "darwin-arm64-137.br"))}}
           (:addons (store/read-meta {:store (path "store")} "renovate" "44.264.1"))))))

(deftest an-addon-that-differs-from-its-pin-fails-the-install
  (let [io (world "addon")]
    (s/define! "renovate" {:source {:npm "renovate" :addons (pin (apply str (repeat 64 "0")))}})
    (let [{:keys [code out]} (s/breto! {} ["install" "node" "renovate"] {:io io})]
      (is (= 1 code))
      (is (str/includes? out "differs from the SHA-256 its definition pins") out)
      (is (not (fs/exists? (path "bin" "renovate"))))
      (is (not (some #{"unpack"} (node-modes))) "nothing unverified is unpacked"))))

(deftest an-addon-pinned-for-another-version-of-its-package-fails
  (let [io (world "addon")]
    (spit (path "re2-version") "1.28.0")
    (let [{:keys [code out]} (s/breto! {} ["install" "node" "renovate"] {:io io})]
      (is (= 1 code))
      (is (str/includes? out "renovate pins the prebuilt addon of re2 1.27.2, and npm resolved re2 1.28.0") out))))

(deftest a-target-without-a-pin-fails
  (let [io (world "addon")]
    (spit (path "target") "linux-musl-arm64-137\n")
    (let [{:keys [code out]} (s/breto! {} ["install" "node" "renovate"] {:io io})]
      (is (= 1 code))
      (is (str/includes? out "pins no prebuilt addon of re2 for linux-musl-arm64-137") out)
      (is (str/includes? out "Pinned targets: darwin-arm64-137, linux-x64-137") out))))

(deftest an-addon-node-cannot-load-fails
  (let [io (world "foreign addon")
        {:keys [code out]} (s/breto! {} ["install" "node" "renovate"] {:io io})]
    (is (= 1 code))
    (is (str/includes? out "wrong ELF class") out)
    (is (not (fs/exists? (path "bin" "renovate"))))))

(deftest moving-the-pin-rebuilds-an-installed-version
  (let [io (world "addon")]
    (s/define! "renovate" {:source {:npm "renovate"}})
    (is (= 0 (:code (s/breto! {} ["install" "node" "renovate"] {:io io}))))
    (is (not (fs/exists? (installed-addon))))
    (testing "the same pin installs nothing again"
      (is (= 0 (:code (s/breto! {} ["install" "renovate"] {:io io}))))
      (is (= 1 (count (str/split-lines (slurp (path "npm.log")))))))
    (s/define! "renovate" {:source {:npm "renovate" :addons (pin (s/sha256 (path "files" "darwin-arm64-137.br")))}})
    (is (= 0 (:code (s/breto! {} ["install" "renovate"] {:io io}))))
    (is (= 2 (count (str/split-lines (slurp (path "npm.log"))))))
    (is (= "addon" (slurp (installed-addon))))
    (testing "an unchanged pin keeps the rebuilt version"
      (is (= 0 (:code (s/breto! {} ["install" "renovate"] {:io io}))))
      (is (= 2 (count (str/split-lines (slurp (path "npm.log")))))))))

(deftest addons-moved-compares-the-pin-of-the-recorded-target
  (let [hash (apply str (repeat 64 "b"))
        pkg {:source {:npm "renovate" :addons (pin hash)}}
        recorded {"re2" {:version "1.27.2" :target "darwin-arm64-137" :sha256 hash}}]
    (is (false? (npm/addons-moved? pkg recorded)))
    (is (false? (npm/addons-moved? {:source {:npm "renovate"}} nil)))
    (is (npm/addons-moved? pkg nil))
    (is (npm/addons-moved? {:source {:npm "renovate"}} recorded))
    (is (npm/addons-moved? pkg (assoc-in recorded ["re2" :version] "1.27.1")))
    (is (npm/addons-moved? pkg (assoc-in recorded ["re2" :target] "linux-arm64-137")))))

(deftest addon-pins-are-checked
  (let [good (get (pin (apply str (repeat 64 "c"))) "re2")]
    (is (s/normalize {:name "renovate" :source {:npm "renovate" :addons {"re2" good}}}))
    (doseq [[why addons] {"no target in the url" {"re2" (assoc good :url "https://example.org/re2.br")}
                          "plain http" {"re2" (assoc good :url "http://example.org/{target}.br")}
                          "a file outside the package" {"re2" (assoc good :file "../re2.node")}
                          "a short hash" {"re2" (assoc good :sha256 {"darwin-arm64-137" "abc"})}
                          "a target without an ABI" {"re2" (assoc good :sha256 {"darwin-arm64" (apply str (repeat 64 "c"))})}
                          "no hashes" {"re2" (assoc good :sha256 {})}
                          "an unknown key" {"re2" (assoc good :mirror "x")}
                          "a missing version" {"re2" (dissoc good :version)}
                          "no npm name" {"RE2" good}
                          "no addon" {}}]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":source :addons maps an npm package name"
                            (s/normalize {:name "renovate" :source {:npm "renovate" :addons addons}}))
          why))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":source :addons pins prebuilt native addons of an :npm source"
                          (s/normalize {:name "x" :source {:pypi "x" :addons {"re2" good}}})))))
