;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.golang-test
  (:require [babashka.fs :as fs]
            [breto.golang :as golang]
            [breto.lockfile :as lockfile]
            [breto.package :as package]
            [breto.proc :as proc]
            [breto.source :as source]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- fake-go
  "A go command that answers `mod download -json` with a module hash naming
  the version, and for `install` writes a script into GOBIN named as go names
  binaries, after the last element that is not a major version, logging the
  environment it ran with. It answers `env GOPROXY` with $FAKE_PROXY, the
  proxy of the user's own go environment. For a generated main package it
  keeps a copy of main.go and go.mod, lists the go.mod requirements for `mod
  edit -json`, the version of each replaced by $FAKE_SELECT when set, and for
  `build` writes a script to the -o path."
  []
  (s/file! "go" (str "#!/bin/sh\n"
                     "if [ \"$*\" = 'env GOPROXY' ]; then echo \"$FAKE_PROXY\"; exit 0; fi\n"
                     "echo \"GOOS=$GOOS GOARCH=$GOARCH GOARM=$GOARM GOAMD64=$GOAMD64\" >> " (path "target.log") "\n"
                     "echo \"GOTOOLCHAIN=$GOTOOLCHAIN CGO_ENABLED=$CGO_ENABLED GOFLAGS=$GOFLAGS GOSUMDB=$GOSUMDB GONOSUMDB=$GONOSUMDB GOPRIVATE=$GOPRIVATE GOINSECURE=$GOINSECURE GOENV=$GOENV\" >> " (path "go.log") "\n"
                     "echo \"GOPROXY=$GOPROXY\" >> " (path "proxy.log") "\n"
                     "case \"$1 $2\" in\n"
                     "  'mod download') target=$4; printf '{\"Path\":\"%s\",\"Version\":\"%s\",\"Sum\":\"h1:%s\"}' \"${target%@*}\" \"${target#*@}\" \"${target#*@}\" ;;\n"
                     "  'mod tidy') pwd > " (path "build.dir") "; cp main.go " (path "main.go.seen") "; cp go.mod " (path "go.mod.seen") " ;;\n"
                     "  'mod edit') printf '{\"Require\":['; sep=; grep \"$(printf '^\\t')\" go.mod | while read -r p v; do printf '%s{\"Path\":\"%s\",\"Version\":\"%s\"}' \"$sep\" \"$p\" \"${FAKE_SELECT:-$v}\"; sep=,; done; printf ']}' ;;\n"
                     "  build*) echo \"$*\" >> " (path "build.log") "; while [ \"$1\" != -o ]; do shift; done; printf '#!/bin/sh\\necho generated\\n' > \"$2\" ;;\n"
                     "  install*) echo \"$*\" >> " (path "install.log") "; for target; do :; done; pkg=${target%@*}; mkdir -p \"$GOBIN\"; name=${pkg##*/}; case \"$name\" in v[0-9]*) rest=${pkg%/*}; name=${rest##*/} ;; esac; printf '#!/bin/sh\\necho %s %s\\n' \"$pkg\" \"${target#*@}\" > \"$GOBIN/$name\" ;;\n"
                     "esac\n")))

(defn- world []
  (s/define! "go" {:source {:github "golang/go"} :asset "go" :verify false})
  (s/define! "govulncheck" {:source {:go "golang.org/x/vuln" :package "golang.org/x/vuln/cmd/govulncheck"}})
  (s/fake-io {"https://github.com/golang/go/releases/download/v1.0.0/go" (fake-go)}
             {"https://github.com/golang/go/releases/latest" "{\"tag_name\":\"v1.0.0\"}"
              "https://proxy.golang.org/golang.org/x/vuln/@latest" "{\"Version\":\"v1.9.0\"}"}
             (atom [])))

(deftest a-go-package-is-built-with-the-installed-go
  (let [io (world)]
    (let [{:keys [code out]} (s/breto! {} ["install" "govulncheck" "go"] {:io io})]
      (is (= 0 code) out)
      (testing "go is installed before what it builds"
        (is (< (str/index-of out "go 1.0.0") (str/index-of out "govulncheck 1.9.0")))))
    (is (= "#!/bin/sh\necho golang.org/x/vuln/cmd/govulncheck v1.9.0\n" (slurp (path "bin" "govulncheck"))))
    (is (= "h1:v1.9.0" (:sum (store/read-meta {:store (path "store")} "govulncheck" "1.9.0"))))
    (is (every? #(= "GOTOOLCHAIN=local CGO_ENABLED=0 GOFLAGS= GOSUMDB=sum.golang.org GONOSUMDB= GOPRIVATE= GOINSECURE= GOENV=off" %) (str/split-lines (slurp (path "go.log")))))))

(deftest a-go-package-is-built-for-the-host-whatever-the-shell-targets
  (testing "a cross-build matrix exporting a foreign target does not reach go install"
    (let [foreign {"GOOS" "windows" "GOARCH" "arm" "GOARM" "7" "GOAMD64" "v4"}
          io (assoc (world) :run-in (fn [command] (proc/run-in (update command :env #(merge foreign %)))))
          {:keys [code out]} (s/breto! {} ["install" "go" "govulncheck"] {:io io})]
      (is (= 0 code) out)
      (is (seq (slurp (path "target.log"))))
      (is (every? #(= "GOOS= GOARCH= GOARM= GOAMD64=" %) (str/split-lines (slurp (path "target.log"))))))))

(deftest the-users-go-env-file-cannot-exempt-modules-from-the-checksum-database
  (is (= "off" (get (golang/environment "gobin") "GOENV")))
  (testing "go itself reads none of what go env -w wrote"
    (if-let [go (fs/which "go")]
      (let [goenv (s/file! "goenv" (str "GONOSUMDB=*\nGONOSUMCHECK=1\nGOPRIVATE=*\nGOINSECURE=*\n"
                                        "GOFLAGS=-mod=mod\nGOSUMDB=off\nGOOS=plan9\nGOPROXY=https://env-file.invalid\n"))
            vars ["GONOSUMDB" "GOPRIVATE" "GOINSECURE" "GOFLAGS" "GOSUMDB" "GOOS" "GOHOSTOS" "GOPROXY"]
            {:keys [exit out err]} (proc/run-in {:command (concat [(str go) "env"] vars)
                                                 :env (merge {"GOENV" goenv "GOPROXY" "https://user.invalid"}
                                                             (golang/environment (path "gobin")))})
            values (zipmap vars (str/split-lines out))]
        (is (= 0 exit) err)
        (is (= {"GONOSUMDB" "" "GOPRIVATE" "" "GOINSECURE" "" "GOFLAGS" "" "GOSUMDB" "sum.golang.org"
                "GOPROXY" "https://user.invalid"}
               (dissoc values "GOOS" "GOHOSTOS")))
        (is (= (get values "GOHOSTOS") (get values "GOOS"))))
      (println "no go on PATH; skipping the run of the real go"))))

(deftest the-users-go-proxy-still-chooses-where-modules-come-from
  (let [io (assoc (world) :run-in (fn [command]
                                    (proc/run-in (update command :env #(merge {"FAKE_PROXY" "https://proxy.example.com,direct"} %)))))
        {:keys [code out]} (s/breto! {} ["install" "go" "govulncheck"] {:io io})]
    (is (= 0 code) out)
    (is (seq (slurp (path "proxy.log"))))
    (is (every? #(= "GOPROXY=https://proxy.example.com,direct" %) (str/split-lines (slurp (path "proxy.log")))))))

(deftest build-tags-reach-go-install
  (let [io (world)]
    (s/define! "skopeo" {:source {:go "go.podman.io/skopeo" :package "go.podman.io/skopeo/cmd/skopeo"
                                  :tags ["containers_image_openpgp" "other"]}})
    (let [io (update io :get-text (fn [get-text]
                                    (fn [url headers]
                                      (if (= url "https://proxy.golang.org/go.podman.io/skopeo/@latest")
                                        "{\"Version\":\"v1.24.1\"}"
                                        (get-text url headers)))))
          {:keys [code out]} (s/breto! {} ["install" "go" "skopeo"] {:io io})]
      (is (= 0 code) out))
    (is (= "install -trimpath -tags=containers_image_openpgp,other go.podman.io/skopeo/cmd/skopeo@v1.24.1\n"
           (slurp (path "install.log"))))))

(deftest build-tags-are-validated
  (doseq [tags [[] "a" ["a,b"] ["-x"] [:a]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"lists build tags"
                          (s/normalize {:name "x" :source {:go "example.com/x" :tags tags}}))
        (pr-str tags))))

(deftest a-go-package-needs-go
  (let [io (world)
        {:keys [code out]} (s/breto! {} ["install" "govulncheck"] {:io io})]
    (is (= 1 code))
    (is (str/includes? out "no go is installed; install go first"))))

(deftest module-paths-are-escaped-for-the-proxy
  (is (= "github.com/!burnt!sushi/toml" (package/go-escape "github.com/BurntSushi/toml")))
  (is (= "https://proxy.golang.org/github.com/!burnt!sushi/toml/@v/{tag}.zip"
         (:url (s/normalize {:name "tomlv" :source {:go "github.com/BurntSushi/toml" :package "github.com/BurntSushi/toml/cmd/tomlv"}}))))
  (is (= "tomlv" (:asset (s/normalize {:name "tomlv" :source {:go "github.com/BurntSushi/toml" :package "github.com/BurntSushi/toml/cmd/tomlv"}})))))

(deftest a-package-outside-the-module-is-refused
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"a package inside that module"
                        (s/normalize {:name "x" :source {:go "golang.org/x/vuln" :package "golang.org/x/tools/cmd/x"}}))))

(deftest a-module-with-a-major-version-suffix-builds-its-binary
  (let [io (world)]
    (s/define! "bar" {:source {:go "github.com/foo/bar/v2"}})
    (let [io (update io :get-text (fn [get-text]
                                    (fn [url headers]
                                      (if (= url "https://proxy.golang.org/github.com/foo/bar/v2/@latest")
                                        "{\"Version\":\"v2.1.0\"}"
                                        (get-text url headers)))))
          {:keys [code out]} (s/breto! {} ["install" "go" "bar"] {:io io})]
      (is (= 0 code) out)
      (is (fs/exists? (path "bin" "bar"))))))

(deftest the-skip-fallback-ignores-go-pre-releases
  (let [pkg (s/normalize {:name "gopls" :source {:go "golang.org/x/tools/gopls"} :skip ["0.16.3"]})
        io {:get-text (fn [url _]
                        (case url
                          "https://proxy.golang.org/golang.org/x/tools/gopls/@latest" "{\"Version\":\"v0.16.3\"}"
                          "https://proxy.golang.org/golang.org/x/tools/gopls/@v/list" "v0.16.2\nv0.16.3\nv0.17.0-pre.1\nv0.0.0-20240101000000-abcdefabcdef\n"))}]
    (is (= "0.16.2" (:version (source/newest pkg io))))))

(def ^:private caddy
  {:source {:go "github.com/caddyserver/caddy/v2"
            :main "github.com/caddyserver/caddy/v2/cmd"
            :imports ["github.com/caddyserver/caddy/v2/modules/standard" "github.com/caddy-dns/cloudflare"]
            :modules {"github.com/caddy-dns/cloudflare" "v0.2.4"}}})

(defn- caddy-world
  "The go world with a caddy that links the cloudflare module into a
  generated main package, caddy's newest release being v2.11.9."
  ([] (caddy-world caddy))
  ([definition]
   (let [io (world)]
     (s/define! "caddy" definition)
     (update io :get-text (fn [get-text]
                            (fn [url headers]
                              (if (= url "https://proxy.golang.org/github.com/caddyserver/caddy/v2/@latest")
                                "{\"Version\":\"v2.11.9\"}"
                                (get-text url headers))))))))

(deftest the-generated-main-package-imports-the-pinned-packages
  (is (= (str "// Code generated by breto. DO NOT EDIT.\n\n"
              "package main\n\n"
              "import (\n"
              "\tentry \"github.com/caddyserver/caddy/v2/cmd\"\n\n"
              "\t_ \"github.com/caddy-dns/cloudflare\"\n"
              "\t_ \"github.com/caddyserver/caddy/v2/modules/standard\"\n"
              ")\n\n"
              "func main() { entry.Main() }\n")
         (golang/main-source caddy)))
  (is (str/ends-with? (golang/main-source (assoc-in caddy [:source :call] "Run")) "func main() { entry.Run() }\n"))
  (is (= (str "module breto.invalid/build\n\n"
              "go 1.21\n\n"
              "require (\n"
              "\tgithub.com/caddy-dns/cloudflare v0.2.4\n"
              "\tgithub.com/caddyserver/caddy/v2 v2.11.9\n"
              ")\n")
         (golang/go-mod (golang/roots caddy "v2.11.9")))))

(deftest a-build-must-link-exactly-the-pinned-versions
  (let [roots {"github.com/caddyserver/caddy/v2" "v2.11.9" "github.com/caddy-dns/cloudflare" "v0.2.4"}
        direct [{"Path" "github.com/caddy-dns/cloudflare" "Version" "v0.2.4"}
                {"Path" "github.com/caddyserver/caddy/v2" "Version" "v2.11.9"}
                {"Path" "github.com/libdns/libdns" "Version" "v1.1.1" "Indirect" true}]]
    (is (= [] (golang/require-problems direct roots)))
    (is (= ["github.com/caddyserver/caddy/v2 is pinned to v2.11.9, and the build selects v2.12.0"]
           (golang/require-problems (assoc-in direct [1 "Version"] "v2.12.0") roots)))
    (is (= ["github.com/libdns/libdns v1.1.1 is required by the build, and no :modules entry pins it"]
           (golang/require-problems (update direct 2 dissoc "Indirect") roots)))
    (is (= ["github.com/caddy-dns/cloudflare is pinned to v0.2.4, and the build does not require it"]
           (golang/require-problems (subvec direct 1) roots)))))

(deftest a-lock-confirms-only-the-modules-the-definition-pins
  (let [wanted {"github.com/caddy-dns/cloudflare" "v0.2.4"}]
    (is (= [] (golang/module-problems {"github.com/caddy-dns/cloudflare" {:version "v0.2.4" :sum "h1:x"}} wanted)))
    (is (= ["github.com/caddy-dns/cloudflare is pinned to v0.2.4, and the lock file names v0.2.3"]
           (golang/module-problems {"github.com/caddy-dns/cloudflare" {:version "v0.2.3" :sum "h1:x"}} wanted)))
    (is (= ["github.com/caddy-dns/cloudflare v0.2.4 is not in the lock file"] (golang/module-problems nil wanted)))
    (is (= ["example.com/gone is in the lock file, and the definition does not name it"]
           (golang/module-problems {"github.com/caddy-dns/cloudflare" {:version "v0.2.4" :sum "h1:x"}
                                    "example.com/gone" {:version "v1.0.0" :sum "h1:y"}}
                                   wanted)))))

(deftest generating-definitions-are-validated
  (is (= "caddy" (:asset (s/normalize (assoc caddy :name "caddy-cloudflare")))))
  (doseq [[change problem] [[#(assoc-in % [:source :modules "github.com/caddy-dns/cloudflare"] "latest") #"exact version"]
                            [#(assoc-in % [:source :modules "github.com/caddy-dns/cloudflare"] "v0.2") #"exact version"]
                            [#(assoc-in % [:source :modules] {}) #"exact version"]
                            [#(assoc-in % [:source :modules "github.com/caddyserver/caddy/v2"] "v2.0.0") #"other than the :go module"]
                            [#(assoc-in % [:source :modules "github.com/x\"y"] "v1.0.0") #"exact version"]
                            [#(assoc-in % [:source :main] "github.com/caddyserver/caddy/v2/cmd\"\nfunc init() {}") #":main names the package"]
                            [#(update % :source dissoc :main) #":main names the package"]
                            [#(assoc-in % [:source :imports] ["../x"]) #":imports lists package paths"]
                            [#(assoc-in % [:source :call] "main") #"exported function"]
                            [#(assoc-in % [:source :package] "github.com/caddyserver/caddy/v2/cmd/caddy") #"exclude each other"]
                            [#(update-in % [:source :imports] conj "github.com/unpinned/plugin") #"inside the :go module or one of :modules"]
                            [#(assoc-in % [:source :modules "github.com/unused/plugin"] "v1.0.0") #"none of :main and :imports is inside"]
                            [#(update % :source dissoc :modules) #"exact version"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo problem (s/normalize (assoc (change caddy) :name "caddy")))
        (pr-str (:source (change caddy))))))

(deftest extra-modules-are-linked-into-a-generated-main-package
  (let [io (caddy-world)
        project (path "project")]
    (fs/create-dirs project)
    (let [{:keys [code out]} (s/breto! {} ["install" "go" "caddy"] {:io io})]
      (is (= 0 code) out))
    (is (= "#!/bin/sh\necho generated\n" (slurp (path "bin" "caddy"))))
    (is (= {:sum "h1:v2.11.9" :modules {"github.com/caddy-dns/cloudflare" {:version "v0.2.4" :sum "h1:v0.2.4"}}}
           (select-keys (store/read-meta {:store (path "store")} "caddy" "2.11.9") [:sum :modules])))
    (is (= (golang/main-source caddy) (slurp (path "main.go.seen"))))
    (is (= (golang/go-mod (golang/roots caddy "v2.11.9")) (slurp (path "go.mod.seen"))))
    (is (re-find #"^build -trimpath -o \S+/gobin/caddy \.$" (str/trim (slurp (path "build.log")))))
    (testing "the generated module lived in breto's work directory, which is gone"
      (let [dir (str/trim (slurp (path "build.dir")))]
        (is (str/starts-with? dir (str (fs/real-path (path "store" "caddy")))))
        (is (not (fs/exists? dir)))
        (is (empty? (filter #(str/starts-with? (str (fs/file-name %)) ".work-") (fs/list-dir (path "store" "caddy")))))
        (is (empty? (fs/list-dir project)))))
    (testing "a build whose roots moved is refused"
      (let [io (assoc io :run-in (fn [command] (proc/run-in (update command :env assoc "FAKE_SELECT" "v9.9.9"))))
            {:keys [code out]} (s/breto! {:store (path "store2") :bin-dir (path "bin2")} ["install" "go" "caddy"] {:io io})]
        (is (= 1 code))
        (is (str/includes? out "github.com/caddy-dns/cloudflare is pinned to v0.2.4, and the build selects v9.9.9"))
        (is (not (fs/exists? (path "bin2" "caddy"))))))
    (testing "a definition that moves a module rebuilds the installed version"
      (s/define! "caddy" (assoc-in caddy [:source :modules "github.com/caddy-dns/cloudflare"] "v0.2.5"))
      (let [{:keys [code out]} (s/breto! {} ["install" "caddy"] {:io io})]
        (is (= 0 code) out))
      (is (= "v0.2.5" (get-in (store/read-meta {:store (path "store")} "caddy" "2.11.9")
                              [:modules "github.com/caddy-dns/cloudflare" :version]))))))

(deftest a-lock-pins-every-module-of-a-generated-build
  (let [io (caddy-world)
        cfg {:registries [(path "packages") (path "shared")]}
        entry #(get-in (lockfile/read-lock (path "shared" "breto.lock")) [:entries "caddy@2.11.9"])
        fresh (fn [n] (assoc cfg :store (path (str "store" n)) :bin-dir (path (str "bin" n))))]
    (fs/create-dirs (path "shared"))
    (spit (path "shared" "@web.edn") (pr-str {:members ["caddy@2.11.9"]}))
    (is (= 0 (:code (s/breto! cfg ["install" "go"] {:io io}))))
    (is (= 0 (:code (binding [*err* (java.io.StringWriter.)] (s/breto! cfg ["lock" (path "shared")] {:io io})))))
    (testing "the lock round-trips the version and hash of every module"
      (is (str/includes? (slurp (path "shared" "breto.lock"))
                         "\"caddy@2.11.9\" {:sum \"h1:v2.11.9\" :modules {\"github.com/caddy-dns/cloudflare\" {:version \"v0.2.4\" :sum \"h1:v0.2.4\"}}}"))
      (is (= {:sum "h1:v2.11.9" :modules {"github.com/caddy-dns/cloudflare" {:version "v0.2.4" :sum "h1:v0.2.4"}}} (entry)))
      (is (= {:expect-sum "h1:v2.11.9" :expect-modules {"github.com/caddy-dns/cloudflare" {:version "v0.2.4" :sum "h1:v0.2.4"}}}
             (lockfile/expectations (entry))))
      (is (= (entry) (get-in (lockfile/parse (lockfile/render (lockfile/read-lock (path "shared" "breto.lock")))) [:entries "caddy@2.11.9"])))
      (let [{:keys [code out]} (s/breto! (fresh 2) ["install" "go" "caddy@2.11.9"] {:io io})]
        (is (= 0 code) out)))
    (testing "a module whose hash differs from the lock is refused before the build"
      (let [locked (entry)]
        (spit (path "shared" "breto.lock")
              (pr-str {"caddy@2.11.9" (assoc-in locked [:modules "github.com/caddy-dns/cloudflare" :sum] "h1:changed=")}))
        (fs/delete-if-exists (path "build.log"))
        (let [{:keys [code out]} (s/breto! (fresh 3) ["install" "go" "caddy@2.11.9"] {:io io})]
          (is (= 1 code))
          (is (str/includes? out "the module hash h1:v0.2.4 of github.com/caddy-dns/cloudflare v0.2.4 differs from h1:changed= in the lock file"))
          (is (not (fs/exists? (path "build.log"))))
          (is (not (fs/exists? (path "bin3" "caddy")))))
        (testing "and so is the version already in the store"
          (let [{:keys [code out]} (s/breto! (fresh 2) ["install" "caddy@2.11.9"] {:io io})]
            (is (= 1 code))
            (is (str/includes? out "in the store differs from the lock file: expected h1:changed=, got h1:v0.2.4"))))
        (spit (path "shared" "breto.lock") (pr-str {"caddy@2.11.9" locked}))))
    (testing "a lock that pins a module at another version is refused"
      (s/define! "caddy" (assoc-in caddy [:source :modules "github.com/caddy-dns/cloudflare"] "v0.2.5"))
      (let [{:keys [code out]} (s/breto! (fresh 4) ["install" "go" "caddy@2.11.9"] {:io io})]
        (is (= 1 code))
        (is (str/includes? out "github.com/caddy-dns/cloudflare is pinned to v0.2.5, and the lock file names v0.2.4"))))
    (testing "breto lock pins a moved module anew"
      (is (= 0 (:code (binding [*err* (java.io.StringWriter.)] (s/breto! cfg ["lock" (path "shared")] {:io io})))))
      (is (= {"github.com/caddy-dns/cloudflare" {:version "v0.2.5" :sum "h1:v0.2.5"}} (:modules (entry)))))))
