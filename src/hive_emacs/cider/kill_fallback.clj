(ns hive-emacs.cider.kill-fallback
  "Kill one named CIDER session's nREPL JVM without Emacs.

   `cider kill-session` normally asks Emacs. When emacsclient does not answer
   (timeout, open breaker, unresponsive daemon) the session's JVM must still be
   stoppable, exactly when the host is under pressure. This namespace finds the
   ONE process that is that session's and signals only it.

   Identity of the session's process, all required:
   - the session is in the published registry (cider-spawns.json), which names
     its port and project-dir;
   - the process's cwd is that project-dir;
   - its command line carries `--port <session port>`;
   - when a listener lookup is available, the pid listening on that port is it.

   Port 7910 is the operator-managed Hive MCP nREPL. It is refused outright,
   whatever the registry claims and whatever process matches: a session naming
   it, a candidate listening on it, and this JVM's own pid are all refusals.

   Pure core (`plan`, `cmdline-port`, `candidates`, `port-file-holds?`); the
   process table, listener lookup, signal and port-file removal are injected
   boundaries so tests never touch a real process."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-dsl.result :as result]
            [hive-emacs.cider.eval-port :as eval-port]
            [hive-emacs.cider.spawn :as spawn]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def protected-ports
  "Ports whose process this namespace never signals. 7910 is the operator's
   Hive MCP nREPL."
  #{7910})

(def unreachable-flags
  "Keys an elisp->result err carries when Emacs, not the verb, failed."
  [:timed-out :circuit-open :emacs-unresponsive :execution-error])

(defn emacs-unreachable?
  "True when ERR (an elisp->result err) says Emacs did not answer, as opposed
   to Emacs answering that the verb failed (an unknown session, say)."
  [err]
  (boolean (some #(get err %) unreachable-flags)))

;; ── pure core ───────────────────────────────────────────────────────────────

(defn cmdline-port
  "The TCP port named by `--port N` or `--port=N` in ARGS (a seq of argv
   strings), or nil."
  [args]
  (let [args (vec args)]
    (some (fn [i]
            (let [a (nth args i)]
              (cond
                (= "--port" a) (some-> (get args (inc i)) eval-port/parse-port)
                (str/starts-with? a "--port=") (eval-port/parse-port (subs a 7)))))
          (range (count args)))))

(defn java-process?
  "True when the argv's program is a java launcher."
  [args]
  (let [prog (first args)]
    (boolean (and prog (re-find #"(^|/)java(\.exe)?$" prog)))))

(defn candidates
  "The process rows of PROCS that are SESSION's nREPL: a java process whose cwd
   is the session's project-dir and whose argv names the session's port."
  [procs {:keys [port project-dir]}]
  (let [want-dir (eval-port/canonical-dir project-dir)]
    (filterv (fn [{:keys [cwd cmdline]}]
               (and (java-process? cmdline)
                    (= port (cmdline-port cmdline))
                    (some? want-dir)
                    (= want-dir (eval-port/canonical-dir cwd))))
             procs)))

(defn- refuse
  [code message]
  (result/err code {:message message}))

(defn plan
  "Decide which pid to signal for SESSION, as a Result.
   (ok {:pid :port :project-dir}) when exactly one process is provably the
   session's; an err naming why nothing may be killed otherwise.

   PROCS are {:pid :cwd :cmdline} rows; LISTENER-PID is the pid listening on the
   session's port, or nil when unknown; PROTECTED-LISTENERS maps each protected
   port to the pid listening on it (or nil); SELF-PID is this JVM's pid."
  [session procs listener-pid protected-listeners self-pid]
  (let [port (eval-port/parse-port (:port session))
        dir  (:project-dir session)]
    (cond
      (nil? session)
      (refuse :cider/kill-fallback-unknown-session
              "the session is not in the published registry, so its process cannot be identified")

      (nil? port)
      (refuse :cider/kill-fallback-no-port
              (str "session " (pr-str (:name session)) " has no port in the registry"))

      (contains? protected-ports port)
      (refuse :cider/kill-fallback-protected-port
              (str "port " port " is the operator-managed Hive MCP nREPL; refusing to signal "
                   "its process. Session " (pr-str (:name session)) " names it."))

      (str/blank? (str dir))
      (refuse :cider/kill-fallback-no-project-dir
              (str "session " (pr-str (:name session)) " has no project-dir in the registry"))

      :else
      (let [found (candidates procs {:port port :project-dir dir})
            pids  (mapv :pid found)
            pid   (first pids)]
        (cond
          (empty? found)
          (refuse :cider/kill-fallback-no-process
                  (str "no java process with cwd " dir " and --port " port " was found"))

          (> (count found) 1)
          (refuse :cider/kill-fallback-ambiguous
                  (str "more than one process matches cwd " dir " and --port " port
                       " (pids " (str/join ", " pids) "); killing none"))

          (= pid self-pid)
          (refuse :cider/kill-fallback-self
                  (str "pid " pid " is this server's own JVM; refusing to signal it"))

          (some (fn [[p lp]] (and lp (= pid lp) (contains? protected-ports p)))
                protected-listeners)
          (refuse :cider/kill-fallback-protected-port
                  (str "pid " pid " listens on a protected port; refusing to signal it"))

          (and listener-pid (not= pid listener-pid))
          (refuse :cider/kill-fallback-listener-mismatch
                  (str "pid " pid " matches cwd and argv but pid " listener-pid
                       " is the one listening on port " port "; killing none"))

          :else
          (result/ok {:pid pid :port port :project-dir dir}))))))

(defn port-file-holds?
  "True when the text of a .nrepl-port names PORT. Pure."
  [text port]
  (and (string? text) (= port (eval-port/parse-port text))))

;; ── boundaries ──────────────────────────────────────────────────────────────

(defn- read-proc-cwd
  [pid]
  (result/rescue nil
    (str (java.nio.file.Files/readSymbolicLink
          (java.nio.file.Paths/get (str "/proc/" pid "/cwd") (make-array String 0))))))

(defn- read-proc-cmdline
  [pid]
  (result/rescue nil
    (->> (str/split (slurp (str "/proc/" pid "/cmdline")) #"\u0000")
         (remove str/blank?)
         vec)))

(def ^:dynamic *process-table-fn*
  "Process-table boundary: (f) -> [{:pid :cwd :cmdline}] of the processes this
   user can inspect (Linux /proc). Tests bind a stub."
  (fn []
    (into []
          (keep (fn [^java.lang.ProcessHandle h]
                  (let [pid (.pid h)
                        cmdline (read-proc-cmdline pid)]
                    (when (seq cmdline)
                      {:pid pid :cwd (read-proc-cwd pid) :cmdline cmdline}))))
          (iterator-seq (.iterator (java.lang.ProcessHandle/allProcesses))))))

(def ^:dynamic *listener-pid-fn*
  "Listener boundary: (f port) -> the pid listening on TCP PORT, or nil when
   none or unknown. Tests bind a stub."
  (fn [port]
    (result/rescue nil
      (let [{:keys [exit out]} (shell/sh "lsof" "-t" "-sTCP:LISTEN" (str "-iTCP:" port))]
        (when (zero? exit)
          (some-> (re-find #"\d+" (str out)) parse-long))))))

(def ^:dynamic *self-pid-fn*
  "This JVM's pid. Tests bind a stub."
  (fn [] (.pid (java.lang.ProcessHandle/current))))

(def ^:dynamic *kill-fn*
  "Signal boundary: (f pid) -> true when the process is gone afterwards. Asks it
   to stop, waits briefly, then forces. Tests bind a stub."
  (fn [pid]
    (if-let [h (let [o (java.lang.ProcessHandle/of (long pid))]
                 (when (.isPresent o) (.get o)))]
      (do (.destroy h)
          (let [gone? (fn [] (not (.isAlive h)))]
            (loop [n 30]
              (cond (gone?) true
                    (zero? n) (do (.destroyForcibly h)
                                  (Thread/sleep 300)
                                  (gone?))
                    :else (do (Thread/sleep 100) (recur (dec n)))))))
      true)))

(def ^:dynamic *port-file-fn*
  "Port-file boundary: (f dir port) -> true when DIR/.nrepl-port named PORT and
   was removed, false otherwise. A file naming another port is never touched.
   Tests bind a stub."
  (fn [dir port]
    (result/rescue false
      (let [f (io/file (str dir) ".nrepl-port")]
        (boolean
         (when (and (.isFile f) (port-file-holds? (slurp f) port))
           (.delete f)))))))

(def ^:dynamic *session-fn*
  "Registry boundary: (f name) -> the published row of session NAME, or nil."
  (fn [name]
    (get (result/rescue {} (spawn/read-registry)) name)))

;; ── shell ───────────────────────────────────────────────────────────────────

(defn kill!
  "Kill session NAME's nREPL JVM without Emacs, as a Result. (ok JSON-text) on a
   kill; an err when the session cannot be proven to own exactly one process.
   Signals only the pid `plan` returns."
  [name]
  (let [session   (*session-fn* name)
        port      (some-> session :port eval-port/parse-port)
        verdict   (plan session
                        (if (and port (not (contains? protected-ports port)))
                          (*process-table-fn*)
                          [])
                        (when (and port (not (contains? protected-ports port)))
                          (*listener-pid-fn* port))
                        (into {} (map (fn [p] [p (*listener-pid-fn* p)])) protected-ports)
                        (*self-pid-fn*))]
    (if (result/err? verdict)
      verdict
      (let [{:keys [pid port project-dir]} (:ok verdict)
            gone? (boolean (*kill-fn* pid))]
        (if gone?
          (result/ok (json/write-str {:killed true
                                      :via "pid-fallback"
                                      :name name
                                      :pid pid
                                      :port port
                                      :project_dir project-dir
                                      :port_file_removed (boolean (*port-file-fn* project-dir port))}))
          (refuse :cider/kill-fallback-survived
                  (str "pid " pid " for session " (pr-str name) " did not exit after a kill")))))))
