;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.run
  "The commands of a project, run with the project's bin directory first on
  PATH and its variables set. A vector :run starts the program directly; a
  string runs through sh -c. Both are templates of {project}, {bin},
  {install-dirs}, {platform}, {os} and {arch}, with {homes} as the deprecated
  name of {install-dirs}; any other braces, such as a shell's ${var}, are
  left alone. A string quotes each value for sh where it stands. A command
  with :limits runs in a systemd scope of its own that caps its CPU, memory
  and IO."
  (:require [babashka.fs :as fs]
            [breto.platform :as platform]
            [breto.secrets :as secrets]
            [briko.shell :as shell]
            [briko.paths :as paths]
            [briko.process :as bprocess]
            [clojure.string :as str]))

(defn template-vars
  "The values commands and project variables can refer to."
  [project-dir bin homes platform]
  {"project" (str project-dir) "bin" (str bin) "install-dirs" (str homes) "homes" (str homes)
   "platform" platform "os" (platform/os-of platform) "arch" (platform/arch-of platform)})

(defn render
  "`s` with each {name} of `vars` replaced by its value."
  [s vars]
  (str/replace s #"\{([a-z-]+)\}" (fn [[whole k]] (get vars k whole))))

(defn render-env
  "`env` with each value rendered, the strings inside a secret spec
  included."
  [env vars]
  (update-vals env #(if (secrets/spec? %)
                      (secrets/map-strings (fn [s] (render s vars)) %)
                      (render % vars))))

(defn- quote-for
  "`value` written so that sh reads it as text where the script stands in
  `state`: backslash-escaped inside double quotes, as a single-quoted word
  between a closing and a reopening ' inside single quotes, and as one
  single-quoted word outside quotes."
  [state value]
  (case state
    :double (str/replace value #"[\\$`\"]" "\\\\$0")
    :single (str "'" (shell/quote-sh value) "'")
    (shell/quote-sh value)))

(defn render-sh
  "`script` with each {name} of `vars` replaced by its value quoted for sh
  where it stands, so a value holding spaces, quotes, $(...) or a backquote
  stays text and one word. The scan follows single quotes, double quotes
  and backslashes; inside $(...) or backquotes a value is quoted as where
  the substitution starts."
  [^String script vars]
  (let [n (count script)
        sb (StringBuilder.)]
    (loop [i 0 state :none]
      (if (>= i n)
        (str sb)
        (let [c (.charAt script i)
              [whole k] (when (= c \{) (re-find #"^\{([a-z-]+)\}" (subs script i)))
              value (when k (get vars k))]
          (cond
            value
            (do (.append sb ^String (quote-for state value))
                (recur (+ i (count whole)) state))

            (and (= c \\) (not= state :single) (< (inc i) n))
            (do (.append sb c)
                (.append sb (.charAt script (inc i)))
                (recur (+ i 2) state))

            :else
            (do (.append sb c)
                (recur (inc i)
                       (case [state c]
                         [:none \'] :single
                         [:none \"] :double
                         [:single \'] :none
                         [:double \"] :none
                         state)))))))))

(defn invocation
  "The program and arguments running `command` named `name` with `args`
  after it: appended to a vector :run, and as \"$@\" of a string one, whose
  template values are quoted for sh."
  [name {:keys [run]} args vars]
  (if (string? run)
    (into ["sh" "-c" (render-sh run vars) name] args)
    (into (mapv #(render % vars) run) args)))

(defn- on-path
  "`command` with its program found on `path`, since a new process looks a
  bare program name up on the PATH of breto, not on the PATH it is given."
  [[program & args :as command] path]
  (if-let [found (when (and path (not (str/includes? program "/")))
                   (some (fn [dir]
                           (let [f (fs/path dir program)]
                             (when (and (fs/regular-file? f) (fs/executable? f)) (str f))))
                         (str/split path (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator)))))]
    (into [found] args)
    command))

(def scope-version
  "The first systemd release whose systemd-run can leave the arguments of a
  scope alone; earlier ones would expand a shell's ${var} themselves."
  254)

(defn systemd-version
  "The release of the systemd-run on PATH, or nil."
  []
  (try (some->> (:out (bprocess/run ["systemd-run" "--version"]))
                (re-find #"^systemd (\d+)") second parse-long)
       (catch Exception _ nil)))

(defn limits-mode
  "How commands with :limits run: :ci skips the limits when CI is set, since a
  CI runner sizes its own machine; :unavailable when no user systemd manager
  of at least scope-version can start a scope; else :on. `getenv` reads a
  variable, `which` finds a program and `version` gives systemd's release."
  ([getenv which] (limits-mode getenv which systemd-version))
  ([getenv which version]
   (let [runtime (paths/runtime-dir {:getenv getenv})]
     (cond (not (str/blank? (getenv "CI"))) :ci
           (not (and (which "systemd-run") (which "systemctl") runtime
                     (or (fs/exists? (fs/path runtime "systemd" "private"))
                         (fs/exists? (fs/path runtime "bus")))
                     (<= scope-version (or (version) 0))))
           :unavailable
           :else :on))))

(defn scope-properties
  "The systemd properties capping a scope at `limits`. Swap is closed off
  with a memory cap, so that a command that needs more is stopped instead of
  paging the machine to a halt."
  [{:keys [cpus memory io-weight]}]
  (cond-> []
    cpus (conj (str "CPUQuota=" (long (Math/ceil (* 100 cpus))) "%"))
    memory (conj (str "MemoryMax=" memory) "MemorySwapMax=0")
    io-weight (conj (str "IOWeight=" io-weight))))

(defn limited
  "`command` started by systemd-run in the scope `unit`, capped at `limits`."
  [command unit limits]
  (-> ["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no" (str "--unit=" unit)]
      (into (mapcat #(vector "--property" %)) (scope-properties limits))
      (conj "--")
      (into command)))

(defn scope-name
  "A unit name for a scope running the command `name`, unique to this run."
  [name]
  (str "breto-" (str/replace name #"[^A-Za-z0-9_.-]" "_") "-"
       (subs (str (java.util.UUID/randomUUID)) 0 8)))

(defn- scope-result
  "The Result of the scope `unit` after it ended, such as \"oom-kill\", and
  clears a failed one so that it does not linger in the user manager."
  [unit]
  (let [scope (str unit ".scope")
        {:keys [launched? timed-out? out]} (bprocess/run ["systemctl" "--user" "show" "--property=Result" "--value" scope])
        result (when (and launched? (not timed-out?)) (str/trim out))]
    (when (and result (not= "success" result))
      (bprocess/run ["systemctl" "--user" "reset-failed" scope]))
    result))

(defn oom-message
  "What to say when the kernel stopped a process of the command `name` for
  using more memory than its `limits` allow."
  [name {:keys [memory]}]
  (str "[ERROR] the command " name " ran out of memory"
       (when memory (str " under its :limits of " memory))
       "; raise :memory in its :limits, or in the :limits of .breto.local.edn for this machine"))

(defn exec!
  "Runs `command` in the terminal and returns its exit code; with `limits`, in
  a capped systemd scope, reporting a process the kernel stopped for running
  out of memory. It runs through briko.process with the terminal's stdin,
  stdout and stderr and without a deadline. It is not stopped when breto's
  JVM shuts down: a Ctrl-C reaches it from the terminal, and it decides
  itself how to end, as a server shutting down gracefully does. A program
  that cannot start throws an ex-info with :breto/problem
  :command-cannot-start. `runner` launches it, nil for the local one, so
  tests hand in briko.process.fake."
  [{:keys [command env dir name limits runner]}]
  (let [command (on-path command (get env "PATH"))
        unit (when limits (scope-name name))
        {:keys [exit launched? err]} (bprocess/run (mapv str (if limits (limited command unit limits) command))
                                                   {:in :inherit :out :inherit :err :inherit
                                                    :extra-env (into {} (map (fn [[k v]] [(str k) (str v)])) env)
                                                    :dir (str dir)
                                                    :timeout-ms :none
                                                    :stop-on-exit? false
                                                    :runner runner})
        _ (when-not launched?
            (let [error (str/trim (str err))]
              (throw (ex-info (str "the command " name " could not start: " error)
                              {:breto/problem :command-cannot-start :command name :dir (str dir)
                               :program (str (first command)) :error error}
                              (java.io.IOException. error)))))
        code exit]
    (when (and limits (= "oom-kill" (scope-result unit)))
      (binding [*out* *err*] (println (oom-message name limits))))
    code))

(defn run-order!
  "Runs each [name command] of `order` that has a :run, the last one with
  `args`, in the project directory or the command's :dir below it, and stops
  at the first that fails. Returns the exit code. `exec` runs one
  invocation, {:command :env :dir :name}, and returns its exit code; the
  invocation carries the command's :limits as well when `limits?`. The
  secrets among the variables are fetched through `resolve-secret`, a
  breto.secrets/resolver, just before the first command that has them
  starts, so a run that stops early fetches none of the later ones."
  ([order opts] (run-order! order opts exec!))
  ([order {:keys [dir env path args vars limits? resolve-secret]} exec]
   (let [[last-name last-command] (last order)
         resolve-secret (or resolve-secret (secrets/resolver secrets/fetch #(System/getenv %)))]
     ;; the arguments go to the last command, so one that runs nothing itself
     ;; would drop them and report success
     (when (and (seq args) (not (:run last-command)))
       (throw (ex-info (str "the command " last-name " only runs its :depends, so it takes no arguments: "
                            (str/join " " args))
                       {:breto/problem :usage :command last-name :args (vec args)})))
     (reduce (fn [_ [name {:keys [run] :as command}]]
               (if-not run
                 0
                 (let [code (exec (cond-> {:command (invocation name command (if (= name last-name) args []) vars)
                                           :env (secrets/resolve-env
                                                 resolve-secret
                                                 (merge env (render-env (:env command {}) vars) {"PATH" path}))
                                           :dir (fs/normalize (fs/path dir (:dir command ".")))
                                           :name name}
                                    (and limits? (:limits command)) (assoc :limits (:limits command))))]
                   (if (zero? code) code (reduced code)))))
             0
             order))))

(defn wrapper
  "The script in a project's bin directory that runs its command `name`
  through breto, so the command works like any other in the project's
  shell."
  [project-dir name]
  (str "#!/bin/sh\nexec breto run --dir " (shell/quote-sh (str project-dir)) " "
       (shell/quote-sh (str name)) " \"$@\"\n"))

(defn program?
  "Whether `file` starts like something the system runs: a script or an ELF or
  Mach-O binary. Packages also link data, such as a jar a command names on a
  classpath, which has to stay readable as itself at its path in the bin
  directory."
  [file]
  (with-open [in (java.io.FileInputStream. (str file))]
    (let [head (byte-array 4)
          magic (vec (map #(bit-and % 0xff) (take (.read in head) head)))]
      (or (= [0x23 0x21] (take 2 magic))
          (contains? #{[0x7f 0x45 0x4c 0x46]
                       [0xfe 0xed 0xfa 0xce] [0xfe 0xed 0xfa 0xcf]
                       [0xce 0xfa 0xed 0xfe] [0xcf 0xfa 0xed 0xfe]
                       [0xca 0xfe 0xba 0xbe]}
                     magic)))))

(defn tool-wrapper
  "The script in a project's bin directory that runs the command `name` of one
  of its packages: `target` directly while `stale-test` is false, else through
  breto exec, which brings the project up to date and runs this script again
  with BRETO_LINKED set, so that the second run cannot loop. The variable is
  unset before the tool starts, so the tools it runs check for themselves. A
  project pinning breto itself links it without this script, whose call to
  breto would find the script again."
  [project-dir name target stale-test]
  (str "#!/bin/sh\n"
       "if [ -z \"${BRETO_LINKED-}\" ] && { " stale-test "; }; then\n"
       "  exec breto exec --dir " (shell/quote-sh (str project-dir)) " " (shell/quote-sh (str name)) " \"$@\"\n"
       "fi\n"
       "unset BRETO_LINKED\n"
       "exec " (shell/quote-sh (str target)) " \"$@\"\n"))

(defn menu
  "The lines naming the commands of `project`, with their descriptions."
  [{:keys [dir commands]}]
  (when (seq commands)
    (let [width (apply max (map count (keys commands)))]
      (cons (str "breto: commands of " dir ", run with breto run [COMMAND]:")
            (for [[name {:keys [description]}] (sort-by key commands)]
              (str "  " name (when description (str (apply str (repeat (- (inc width) (count name)) " ")) description))))))))
