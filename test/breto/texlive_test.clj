;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.texlive-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.checksum :as checksum]
            [breto.diagnose :as diagnose]
            [breto.http :as http]
            [breto.install :as install]
            [breto.openpgp-fixture :as f]
            [breto.package :as package]
            [breto.platform :as platform]
            [breto.sealed :as sealed]
            [breto.source :as source]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [breto.texlive :as texlive]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [org.httpkit.server :as server]))

(use-fixtures :each s/with-root)

(def ^:private mirror "https://mirror.example.org/pub/tex/historic")
(def ^:private repo (str mirror "/systems/texlive/2025/tlnet-final"))
(def ^:private t0 1700000000)

(def ^:private arch (texlive/arch (platform/detect)))

(def ^:private archs ["x86_64-linux" "aarch64-linux" "universal-darwin"])

(def ^:private tlpdb-packages
  "The packages of the fake database, as [name depends container?]."
  (concat
   [["scheme-basic" ["collection-basic" "collection-latex"] true]
    ["collection-basic" ["kpathsea" "pdftex" "00texlive.config" "missing-package"] true]
    ["collection-latex" ["latex"] true]
    ["collection-extra" ["extra"] true]
    ["00texlive.config" [] false]
    ["pdftex" ["pdftex.ARCH"] true]
    ["latex" [] true]
    ["extra" [] true]
    ["kpathsea" ["kpathsea.ARCH"] true]
    ["texlive-scripts" ["tlperl.windows"] true]
    ["hyphen-base" [] true]
    ["tlperl.windows" [] true]
    ["unused" [] true]]
   (for [a archs p ["pdftex" "kpathsea"]] [(str p "." a) [] true])))

(defn- container-text [name] (str "container of " name "\n"))

(defn- sha512 [text]
  (apply str (map #(format "%02x" (bit-and % 0xff))
                  (.digest (java.security.MessageDigest/getInstance "SHA-512") (.getBytes ^String text "UTF-8")))))

(def ^:private release-config
  "The depends of 00texlive.config in a frozen tlnet-final of 2025."
  ["frozen/1" "minrelease/2016" "release/2025"])

(defn- tlpdb-text
  ([] (tlpdb-text release-config))
  ([config]
   (str/join "\n" (for [[name depends container?] tlpdb-packages
                         :let [depends (if (= name "00texlive.config") config depends)]]
                   (str "name " name "\n"
                        "category Package\n"
                        "revision 1\n"
                        "shortdesc the " name " package\n"
                        (apply str (map #(str "depend " % "\n") depends))
                        (when container?
                          (str "containersize 20\n"
                               "containerchecksum " (str/upper-case (sha512 (container-text name))) "\n"
                               "doccontainerchecksum " (apply str (repeat 128 "0")) "\n"))
                        "runfiles size=1\n"
                        " texmf-dist/tex/" name "/" name ".sty\n")))))

(defn- fake-install-tl
  "An install-tl that records how it was run, checks the local repository
  holds the package database, and installs a pdftex for the architecture
  its profile names into the TEXDIR there. While the file install-tl-fails
  exists, it fails halfway."
  []
  (str "#!/bin/sh\n"
       "echo \"$*\" >> " (path "install-tl.log") "\n"
       "while [ $# -gt 0 ]; do\n"
       "  case \"$1\" in\n"
       "    -repository) repo=$2; shift ;;\n"
       "    -profile) profile=$2; shift ;;\n"
       "  esac\n"
       "  shift\n"
       "done\n"
       "[ -f \"$repo/tlpkg/texlive.tlpdb\" ] || { echo \"no database in $repo\" >&2; exit 3; }\n"
       "texdir=$(sed -n 's/^TEXDIR //p' \"$profile\")\n"
       "arch=$(sed -n 's/^binary_\\(.*\\) 1$/\\1/p' \"$profile\")\n"
       "if [ -e " (path "install-tl-fails") " ]; then mkdir -p \"$texdir/bin\"; echo 'the installer broke' >&2; exit 4; fi\n"
       "mkdir -p \"$texdir/bin/$arch\"\n"
       "ls \"$repo/archive\" > \"$texdir/containers.txt\"\n"
       "cp \"$profile\" \"$texdir/profile.txt\"\n"
       "env > \"$texdir/env.txt\"\n"
       "printf '#!/bin/sh\\necho pdfTeX fake\\n' > \"$texdir/bin/$arch/pdftex\"\n"
       "chmod +x \"$texdir/bin/$arch/pdftex\"\n"
       "ln -s pdftex \"$texdir/bin/$arch/pdflatex\"\n"))

(defn- installer-tarball []
  (let [dir (path "build" "install-tl-20260301")
        out (path "files" "install-tl-unx.tar.gz")]
    (fs/create-dirs dir)
    (fs/create-dirs (path "files"))
    (spit (str (fs/path dir "install-tl")) (fake-install-tl))
    (process/shell "tar" "--create" "--gzip" "--file" out "--directory" (path "build") "install-tl-20260301")
    out))

(defn- signing-key
  "A primary key with a signing subkey, as TeX Live's, made at t0."
  []
  (let [primary (f/keypair :rsa t0)
        sub (f/keypair :rsa t0)]
    {:primary primary :sub sub :cert (f/certificate primary :subkeys [{:key sub :flags 0x02}])}))

(def ^:private the-key (delay (signing-key)))
(def ^:private other-key (delay (signing-key)))

(defn- definition
  ([] (definition @the-key))
  ([{:keys [primary cert]}]
   {:source {:texlive "2025" :mirror mirror :collections ["collection-extra"]}
    :signature {:openpgp {:fingerprint (:fingerprint primary) :key (f/armored-key cert)}}}))

(defn- world
  "The fake mirror as {:files :texts}, with `changes` applied: :sums-for
  replaces the bytes a checksum file is served with after signing, :signer
  signs with another key, :tlpdb and :container serve other bytes, :config
  gives 00texlive.config of a database that is signed as served."
  [& {:keys [signer sums-for tlpdb container drop-files config] :or {config release-config}}]
  (let [{:keys [sub]} (or signer @the-key)
        tlpdb-file (s/file! "texlive.tlpdb" (or tlpdb (tlpdb-text config)))
        installer (installer-tarball)
        signed {"install-tl-unx.tar.gz" (str (checksum/digest "SHA-512" installer) "  install-tl-unx.tar.gz\n")
                "texlive.tlpdb" (str (checksum/digest "SHA-512" (s/file! "signed.tlpdb" (tlpdb-text config))) "  texlive.tlpdb\n")}
        sums (into {} (for [[name text] signed]
                        [name {:sums (s/file! (str name ".sha512") (get sums-for name text))
                               :asc (s/file! (str name ".sha512.asc")
                                             (f/armored-sig (f/data-signature sub text (+ t0 100) :type 1)))}]))
        containers (into {} (for [[name _ container?] tlpdb-packages :when container?]
                              [(str repo "/archive/" name ".tar.xz")
                               (s/file! (str name ".tar.xz") (if (= name container) "tampered" (container-text name)))]))
        perl (s/file! "perl" "#!/bin/sh\nexec sh \"$@\"\n")
        files (merge containers
                     {(str repo "/install-tl-unx.tar.gz") installer
                      (str repo "/install-tl-unx.tar.gz.sha512") (:sums (sums "install-tl-unx.tar.gz"))
                      (str repo "/install-tl-unx.tar.gz.sha512.asc") (:asc (sums "install-tl-unx.tar.gz"))
                      (str repo "/tlpkg/texlive.tlpdb") tlpdb-file
                      (str repo "/tlpkg/texlive.tlpdb.sha512") (:sums (sums "texlive.tlpdb"))
                      (str repo "/tlpkg/texlive.tlpdb.sha512.asc") (:asc (sums "texlive.tlpdb"))
                      "https://github.com/skaji/relocatable-perl/releases/download/5.44.0.0/perl" perl})]
    {:files (apply dissoc files drop-files)
     :texts {"https://github.com/skaji/relocatable-perl/releases/latest" "{\"tag_name\":\"5.44.0.0\"}"}}))

(defn- install!
  [{:keys [files texts]} & {:keys [packages] :or {packages ["relocatable-perl" "texlive"]}}]
  (s/define! "relocatable-perl" {:source {:github "skaji/relocatable-perl"} :tag-prefix "" :asset "perl"
                                 :bins {"perl" "perl"} :verify false})
  (s/define! "texlive" (definition))
  (let [requests (atom [])
        result (s/breto! {} (into ["install"] packages) {:io (s/fake-io files texts requests)})]
    (assoc result :requests @requests)))

(def ^:private version-dir #(store/version-dir {:store (path "store")} "texlive" "2025"))

(def ^:private expected-containers
  (sort (concat ["collection-basic.tar.xz" "collection-extra.tar.xz" "collection-latex.tar.xz" "extra.tar.xz"
                 "hyphen-base.tar.xz" "kpathsea.tar.xz" "latex.tar.xz" "pdftex.tar.xz" "scheme-basic.tar.xz"
                 "texlive-scripts.tar.xz"]
                (map #(str % "." arch ".tar.xz") ["kpathsea" "pdftex"]))))

(deftest tex-live-installs-from-a-repository-of-verified-downloads
  (let [{:keys [code out requests]} (install! (world))
        dir (version-dir)]
    (is (= 0 code) out)
    (testing "perl is installed before what it installs"
      (is (< (str/index-of out "relocatable-perl") (str/index-of out "texlive 2025"))))
    (testing "every command of the binaries directory is linked"
      (is (= "#!/bin/sh\necho pdfTeX fake\n" (slurp (path "bin" "pdftex"))))
      (is (fs/exists? (path "bin" "pdflatex"))))
    (testing "the repository holds exactly the containers of the selection"
      (is (= expected-containers (sort (str/split-lines (slurp (str (fs/path dir "containers.txt"))))))))
    (testing "nothing outside the selection is downloaded, and no doc container"
      (is (not-any? #(str/includes? % "/unused") requests))
      (is (not-any? #(str/includes? % "windows") requests))
      (is (not-any? #(str/includes? % ".doc.") requests)))
    (testing "the profile installs the scheme's and the extra collections into the version directory"
      (let [profile (slurp (str (fs/path dir "profile.txt")))]
        (is (str/includes? profile "selected_scheme scheme-basic\n"))
        (is (str/includes? profile (str "TEXDIR " dir "\n")))
        (is (str/includes? profile (str "binary_" arch " 1\n")))
        (is (str/includes? profile "collection-basic 1\ncollection-latex 1\ncollection-extra 1\n"))
        (is (str/includes? profile "tlpdbopt_install_docfiles 0\n"))
        (is (str/includes? profile "instopt_adjustpath 0\n"))))
    (testing "install-tl runs on breto's perl, verifies nothing itself and keeps out of the user's home"
      (let [[line] (str/split-lines (slurp (path "install-tl.log")))
            env (slurp (str (fs/path dir "env.txt")))
            perl-dir (str (fs/parent (fs/path (store/version-dir {:store (path "store")} "relocatable-perl" "5.44.0.0") "perl")))]
        (is (re-find #"-repository \S+/\.work-[^/ ]+/repository -profile \S+/texlive.profile -no-verify-downloads -no-interaction$" line))
        (is (str/includes? env (str "PATH=" perl-dir ":")))
        (is (re-find #"(?m)^HOME=\S+/\.work-[^/]+/home$" env))))
    (is (sealed/sealed? dir))
    (testing "the recorded hash is that of the manifest of the two signed checksums"
      (let [meta (store/read-meta {:store (path "store")} "texlive" "2025")
            manifest (texlive/manifest {"install-tl-unx.tar.gz" (checksum/digest "SHA-512" (path "files" "install-tl-unx.tar.gz"))
                                        "texlive.tlpdb" (sha512 (tlpdb-text))})]
        (is (:verified meta))
        (is (:signed meta))
        (is (= (s/sha256 (s/file! "manifest" manifest)) (:sha256 meta)))))))

(deftest tex-live-needs-relocatable-perl
  (let [{:keys [code out requests]} (install! (world) :packages ["texlive"])]
    (is (= 1 code))
    (is (str/includes? out "no relocatable-perl is installed; install relocatable-perl first"))
    (testing "before anything is downloaded"
      (is (not-any? #(str/starts-with? % repo) requests)))
    (is (not (fs/exists? (version-dir))))))

(defn- refused [w]
  (let [{:keys [code out requests] :as result} (install! w)]
    (is (= 1 code) out)
    (is (str/includes? out "[FAIL] texlive"))
    (is (not (fs/exists? (path "install-tl.log"))) "install-tl never ran")
    (is (not (fs/exists? (version-dir))))
    (assoc result :requests requests)))

(deftest a-checksum-file-that-does-not-match-its-signature-is-refused
  (let [{:keys [out requests]} (refused (world :sums-for {"texlive.tlpdb" (str (apply str (repeat 128 "a")) "  texlive.tlpdb\n")}))]
    (is (str/includes? out "OpenPGP signature of texlive.tlpdb.sha512 does not verify"))
    (testing "the package database is never downloaded"
      (is (not-any? #(str/ends-with? % "/tlpkg/texlive.tlpdb") requests)))))

(deftest a-signature-by-another-key-is-refused
  (let [{:keys [out]} (refused (world :signer @other-key))]
    (is (str/includes? out "which the pinned certificate does not hold"))))

(deftest a-missing-signature-is-refused
  (let [{:keys [out]} (refused (world :drop-files [(str repo "/install-tl-unx.tar.gz.sha512.asc")]))]
    (is (str/includes? out "install-tl-unx.tar.gz.sha512.asc"))))

(deftest a-package-database-that-differs-from-its-signed-checksum-is-refused
  (let [{:keys [out requests]} (refused (world :tlpdb (str (tlpdb-text) "\nname planted\ncontainerchecksum 00\n")))]
    (is (str/includes? out "checksum mismatch for texlive.tlpdb"))
    (is (not-any? #(str/includes? % "/archive/") requests))))

(deftest a-signed-database-of-another-year-is-refused
  (let [{:keys [out requests]} (refused (world :config ["frozen/1" "release/2023"]))]
    (is (str/includes? out "release/2023"))
    (is (str/includes? out "2025"))
    (is (not-any? #(str/includes? % "/archive/") requests))))

(deftest a-signed-database-that-is-not-frozen-is-refused
  (let [{:keys [out]} (refused (world :config ["release/2025"]))]
    (is (str/includes? out "not frozen"))))

(deftest a-container-that-differs-from-the-database-is-refused
  (let [{:keys [out]} (refused (world :container "latex"))]
    (is (str/includes? out "checksum mismatch for latex.tar.xz"))))

(deftest a-failed-installer-leaves-no-version-behind
  (spit (path "install-tl-fails") "")
  (let [{:keys [code out]} (install! (world))]
    (is (= 1 code))
    (is (str/includes? out "install-tl for TeX Live 2025 failed: the installer broke"))
    (is (not (fs/exists? (version-dir))))))

(deftest a-lock-hash-needs-only-the-signed-checksums
  (let [{:keys [files texts]} (world)
        requests (atom [])
        pkg (s/normalize (assoc (definition) :name "texlive"))
        {:keys [sha256 asset]} (install/download-hash! {:store (path "store")} (s/fake-io files texts requests) pkg nil)]
    (is (= texlive/manifest-name asset))
    (is (= (s/sha256 (s/file! "manifest" (texlive/manifest {"install-tl-unx.tar.gz" (checksum/digest "SHA-512" (path "files" "install-tl-unx.tar.gz"))
                                                           "texlive.tlpdb" (sha512 (tlpdb-text))})))
           sha256))
    (is (every? #(str/includes? % ".sha512") @requests))
    (testing "a lock entry that names other checksums stops the install"
      (s/define! "relocatable-perl" {:source {:github "skaji/relocatable-perl"} :tag-prefix "" :asset "perl" :bins {"perl" "perl"} :verify false})
      (let [e (try (install/install! {:store (path "store") :bin-dir (path "bin")} (s/fake-io files texts (atom []))
                                     pkg {:expect-sha256 (apply str (repeat 64 "0")) :perl (path "files" "perl")})
                   nil
                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :checksum-mismatch (:breto/problem e)))
        (is (= :lockfile (:origin e)))
        (is (not (fs/exists? (version-dir))))))))

(deftest the-package-database-is-read-for-dependencies-and-containers
  (let [db (texlive/read-tlpdb (s/file! "db" (tlpdb-text)))]
    (is (= ["pdftex.ARCH"] (:depends (db "pdftex"))))
    (is (= (sha512 (container-text "latex")) (:checksum (db "latex"))))
    (is (nil? (:checksum (db "00texlive.config"))))
    (testing "file lists are not read as fields"
      (is (not-any? #(str/starts-with? % "texmf-dist") (keys db))))
    (testing "the selection follows install-tl"
      (let [selected (texlive/selection db "scheme-basic" ["collection-extra"] "aarch64-linux")]
        (is (some #{"pdftex.aarch64-linux"} selected))
        (is (not-any? #{"pdftex.x86_64-linux" "tlperl.windows" "missing-package" "unused"} selected))
        (is (some #{"00texlive.config"} selected))
        (is (= selected (sort selected)))))
    (is (= ["collection-basic" "collection-latex" "collection-extra"]
           (texlive/collections db "scheme-basic" ["collection-extra" "collection-basic"])))
    (testing "a scheme or collection the database lacks"
      (is (= ["scheme-full"] (:missing (try (texlive/selection db "scheme-full" [] "x86_64-linux")
                                            (catch clojure.lang.ExceptionInfo e (ex-data e))))))
      (is (= ["collection-nope"] (:missing (try (texlive/selection db "scheme-basic" ["collection-nope"] "x86_64-linux")
                                                (catch clojure.lang.ExceptionInfo e (ex-data e))))))
      (is (str/includes? (:summary (diagnose/diagnose (ex-info "x" {:breto/problem :texlive-selection :package "texlive" :missing ["collection-nope"]}) nil))
                         "do not match TeX Live's package database")))))

(deftest repositories-and-architectures
  (is (= "https://ftp.math.utah.edu/pub/tex/historic/systems/texlive/2024/tlnet-final" (texlive/repository {:texlive "2024"})))
  (is (= (str repo) (texlive/repository {:texlive "2025" :mirror (str mirror "/")})))
  (is (= "universal-darwin" (texlive/arch "darwin-aarch64")))
  (is (= "universal-darwin" (texlive/arch "darwin-x86_64")))
  (is (= "aarch64-linux" (texlive/arch "linux-aarch64")))
  (is (= (sort platform/known) (texlive/supported-platforms))))

(deftest definitions-are-validated
  (let [pkg (s/normalize (assoc (definition) :name "texlive"))]
    (is (= "2025" (:version (source/latest pkg nil))))
    (is (= (str "bin/" arch) (:bin-dir pkg)))
    (is (= (str repo "/tlpkg/texlive.tlpdb.sha512") (:url (package/artifact pkg {:tag "2025" :version "2025"})))))
  (doseq [[change message] [[#(assoc-in % [:source :texlive] "latest") "names a past TeX Live year"]
                            [#(assoc-in % [:source :scheme] "basic") "names a past TeX Live year"]
                            [#(assoc-in % [:source :collections] ["latexextra"]) "names a past TeX Live year"]
                            [#(assoc-in % [:source :mirror] "http://mirror.example.org") "names a past TeX Live year"]
                            [#(assoc-in % [:source :tlmgr] true) "names a past TeX Live year"]
                            [#(dissoc % :signature) "needs :signature {:openpgp"]
                            [#(assoc-in % [:signature :bundle] "x.asc") "needs :signature {:openpgp"]
                            [#(assoc-in % [:signature :openpgp :fingerprint] (:fingerprint (:primary @other-key))) "cannot serve"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo (re-pattern (java.util.regex.Pattern/quote message))
                          (s/normalize (change (assoc (definition) :name "texlive")))))))

(deftest the-profile-changes-nothing-outside-the-version-directory
  (let [profile (texlive/profile "/s/texlive/2025" "2025" "x86_64-linux" "scheme-basic" ["collection-basic"])]
    (is (str/includes? profile "TEXMFHOME ~/texmf\n"))
    (is (str/includes? profile "TEXMFVAR ~/.texlive2025/texmf-var\n"))
    (is (str/includes? profile "TEXMFSYSVAR /s/texlive/2025/texmf-var\n"))
    (is (str/includes? profile "tlpdbopt_desktop_integration 0\n"))
    (is (str/includes? profile "tlpdbopt_file_assocs 0\n"))
    (is (str/includes? profile "instopt_adjustrepo 0\n"))))

(defn- serve-dir
  "Serves the files below `root` on loopback, a 404 for anything else."
  [root]
  (server/run-server (fn [{:keys [uri]}]
                       (let [file (fs/path root (subs uri 1))]
                         (if (and (fs/regular-file? file) (not (str/includes? uri "..")))
                           {:status 200 :body (fs/file file)}
                           {:status 404 :body "not found"})))
                     {:port 0 :ip "127.0.0.1" :legacy-return-value? false}))

(deftest a-mirror-over-loopback-http-assembles-the-repository
  (let [{:keys [files]} (world)
        root (path "mirror")
        _ (doseq [[url file] files :when (str/starts-with? url mirror)
                  :let [target (fs/path root (subs url (inc (count mirror))))]]
            (fs/create-dirs (fs/parent target))
            (fs/copy file target))
        srv (serve-dir root)]
    (try
      (let [base (str "http://127.0.0.1:" (server/server-port srv))
            pkg (assoc-in (assoc (definition) :name "texlive") [:source :mirror] base)
            work (path "work")
            fetched (texlive/fetch! (http/client nil) pkg (platform/detect) work true (+ t0 1000) {})]
        (is (= expected-containers (sort (map (comp str fs/file-name) (fs/list-dir (fs/path (:repository fetched) "archive"))))))
        (is (fs/exists? (fs/path (:repository fetched) "tlpkg" "texlive.tlpdb")))
        (is (fs/exists? (:installer-archive fetched)))
        (is (= ["collection-basic" "collection-latex" "collection-extra"] (:collections fetched))))
      (finally (server/server-stop! srv)))))
