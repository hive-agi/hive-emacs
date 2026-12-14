(ns hive-emacs.tools.cider
  "CIDER verb handlers for the `code` tool's :cider subtree — addon-owned.

   Every verb generates elisp against the hive-mcp-cider bridge and evaluates
   it through hive-emacs.client. The subtree is contributed to the host's
   `code` composite tool at addon init (addon wins over the core shadow);
   hive-mcp core needs no cider knowledge.

   spawn accepts the full CLI surface: extra_args, aliases, extra_deps,
   middleware — see hive-mcp-cider-nrepl-build-command."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as result]
            [hive-emacs.client :as ec]
            [hive-emacs.liveness :as liveness]
            [hive-emacs.elisp :as el]
            [hive-emacs.tools.support :as tool]
            [taoensso.timbre :as log]
            [hive-emacs.runtime-ports :as rt-ports]
            [hive-emacs.repl.boundary :as repl]
            [hive-emacs.repl.profile :as repl-profile]
            [hive-emacs.attention :as attention]
            [hive-emacs.bridge-loader :as bridge]
            [hive-emacs.cider.spawn :as spawn]
            [hive-emacs.cider.introspection :as intro]
            [hive-emacs.tools.list-param :as list-param]
            [hive-emacs.cider.spawn-dir :as spawn-dir]
            [hive-emacs.cider.alias-compose :as alias-compose]
            [hive-emacs.cider.eval-port :as eval-port]
            [hive-emacs.cider.heap :as heap]
            [hive-emacs.cider.heap-cap :as heap-cap]
            [hive-emacs.cider.direct-eval :as direct-eval]
            [hive-emacs.cider.admission :as admission]
            [hive-emacs.cider.kill-fallback :as kill-fallback]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

;;; =============================================================================
;;; Boundary seam (DIP): the only host effect is evaluating elisp
;;; =============================================================================

(defn- eval-through-bridge
  "Evaluate CODE in Emacs with the bridge loaded, TIMEOUT-MS nil meaning the
   client default. Re-arms the bridge load when the evaluation fails or the
   response reports the bridge missing. Returns the evaluator response map."
  [code timeout-ms]
  (bridge/ensure-loaded-once! ec/eval-elisp-with-timeout)
  (let [{:keys [success result] :as response}
        (if timeout-ms
          (ec/eval-elisp-with-timeout code timeout-ms)
          (ec/eval-elisp code))]
    (when (or (not success)
              (and (string? result) (str/includes? result "not loaded")))
      (bridge/invalidate-ready!))
    response))

(def ^:dynamic *eval-fn*
  "Elisp evaluation boundary: (f code) or (f code timeout-ms) ->
   {:success bool :result any :error any}. The default loads the Emacs-side
   bridge before evaluating. Tests bind a stub recording calls."
  (fn
    ([code] (eval-through-bridge code nil))
    ([code timeout-ms] (eval-through-bridge code timeout-ms))))

(def ^:dynamic *attention-fn*
  "Emacs-waits-for-input boundary: (f) -> paragraph naming the impeding
   prompt, or nil. Read from disk by hive-emacs.attention, never over
   emacsclient, so it answers while a prompt has emacsclient blocked. Tests
   bind a stub."
  attention/timeout-hint)

(defn- waiting-prompt
  "The impeding-prompt paragraph, or nil. Never throws."
  []
  (result/rescue nil (*attention-fn*)))

;;; =============================================================================
;;; Result plumbing (local — support/try-result does not catch, core's does)
;;; =============================================================================

(defn- elisp->result
  "Execute elisp and convert response to Result.
   {:success true :result r} -> (ok r), {:success false :error e} -> (err ...)
   An emacsclient timeout carries :timed-out true in the err.
   Optional timeout-ms overrides the default emacsclient timeout."
  ([elisp] (elisp->result elisp nil))
  ([elisp timeout-ms]
   (let [{:keys [success result error timed-out]}
         (if timeout-ms
           (*eval-fn* elisp timeout-ms)
           (*eval-fn* elisp))]
     (if success
       (result/ok result)
       (result/err :cider/elisp-failed
                   (cond-> {:message (str error)}
                     timed-out (assoc :timed-out true)))))))

(defn- try-result
  "Execute thunk f returning Result; catch unexpected exceptions as error Result."
  [category f]
  (try
    (f)
    (catch Exception e
      (log/error e (str (name category) " failed"))
      (result/err category {:message (.getMessage e)}))))

(defn- result->mcp
  "Convert Result to MCP response: ok -> mcp-success, err -> mcp-error."
  [r]
  (if (result/ok? r)
    (tool/mcp-success (:ok r))
    (cond-> (tool/mcp-error (str "Error: " (or (:message r) (:error r))))
      (keyword? (:error r)) (assoc :error (:error r))
      (= :cider/insufficient-memory (:error r)) (merge (dissoc r :message :error)))))

(defn with-waiting-prompt
  "Attach an impeding Emacs prompt, if any, to a spawn Result.

   spawn answers \"starting\" before CIDER has done anything that can ask a
   question, so an ok carries the prompt only when one is ALREADY waiting (a
   JSON object result gains \"attention\"; anything else gets the paragraph
   appended). The prompts jack-in raises later arrive on every subsequent
   tool response as the ---EMACS-ATTENTION--- block. An error already names
   the prompt when it came from an emacsclient timeout, so it is left alone
   unless it does not."
  [r]
  (if-let [prompt (waiting-prompt)]
    (if (result/ok? r)
      (let [v (:ok r)
            parsed (when (string? v)
                     (result/rescue nil (json/read-str v)))]
        (result/ok (if (map? parsed)
                     (json/write-str (assoc parsed "attention" prompt))
                     (str v "\n\n" prompt))))
      ;; The timeout's copy was rendered a few seconds earlier, so its "(Ns)"
      ;; differs; the marker, not the text, says it is already there.
      (cond-> r
        (not (str/includes? (str (:message r)) "WAITING FOR INPUT"))
        (update :message #(str % "\n" prompt))))
    r))

(defn- handle-elisp
  "Common handler: execute elisp via try-result boundary, return MCP response."
  ([category elisp] (handle-elisp category elisp nil))
  ([category elisp timeout-ms]
   (result->mcp (try-result category #(elisp->result elisp timeout-ms)))))

(defn- session-arg
  "Normalize a session_name param for the elisp boundary: blank becomes nil."
  [session-name]
  (when-not (str/blank? session-name) session-name))

(defn- named-session
  "The session PARAMS name, or nil: session_name, then name (the spawn's word
   for it), then session. Every spelling routes to that session; none of them
   may be dropped, because a dropped name sends the eval to the default
   connection."
  [{:keys [session_name session] spawn-name :name}]
  (or (session-arg session_name) (session-arg spawn-name) (session-arg session)))

(defn- current-directory
  "The caller's working directory, from the injected runtime port. Nil when no
   host configured one — a bare REPL or test has no request context. The port
   is the only seam: this addon never names a host namespace.

   Aliased rt-ports, not runtime-ports: contribute!/retract! bind a local of
   that name for the host's injected port vocabulary."
  []
  (result/rescue nil (rt-ports/current-directory)))

;;; =============================================================================
;;; Auto-connect helpers
;;; =============================================================================

(defn- cider-not-connected-error?
  [error]
  (and (string? error)
       (str/includes? (str/lower-case error) "cider not connected")))

(defn- list-sessions*
  "List CIDER sessions. Returns Result with session vector. TIMEOUT-MS bounds
   the emacsclient call; nil means the client default."
  ([] (list-sessions* nil))
  ([timeout-ms]
   (result/let-ok [raw (elisp->result (el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-list-sessions)
                                      timeout-ms)]
                  (result/try-effect* :cider/parse-sessions
                                      (let [parsed (json/read-str raw :key-fn keyword)]
                                        (if (vector? parsed) parsed (vec parsed)))))))

(defn- find-connected-session
  "Find a connected session. When project-dir is supplied, only matches
   sessions whose :project-dir equals it (trailing-slash normalized)."
  ([sessions] (find-connected-session sessions nil))
  ([sessions project-dir]
   (let [norm (fn [d] (some-> d str (str/replace #"/+$" "")))
         target (norm project-dir)]
     (some (fn [s]
             (when (and (= "connected" (:status s))
                        (or (nil? target)
                            (= target (norm (:project-dir s)))))
               (:name s)))
           sessions))))

(defn- caller-id
  [params]
  (or (:_caller_id params) (:agent_id params)))

(defn- ram-gate-refusal
  "An admission Result before any spawn, or nil. The uninitialized addon
   keeps its old behavior and needs no extra Emacs call in unit tests."
  [project-dir params]
  (when (admission/enabled?)
    (let [sessions (list-sessions*)]
      (when (result/err? sessions)
        (log/warn "cider RAM gate could not list connected sessions"
                  {:error (:error sessions)}))
      (admission/check {:caller-id (caller-id params)
                        :project-dir (admission/normalize-dir project-dir)
                        :sessions (when (result/ok? sessions) (:ok sessions))}))))

(def ^:dynamic *reap-fn*
  "Injected orphan-reaper port; tests observe calls without reaching Emacs."
  nil)

(defn- reap-orphaned!
  []
  (try
    (if *reap-fn*
      (*reap-fn*)
      (let [sessions (list-sessions*)]
        (admission/reap!
         {:sessions-fn #(if (result/ok? sessions) (:ok sessions) [])
          :stop-fn (fn [session]
                     (let [r (elisp->result
                              (el/require-and-call 'hive-mcp-cider
                                                   'hive-mcp-cider-kill-session
                                                   (:name session)))]
                       (result/ok? r)))
          :shout-fn (fn [message]
                      (log/info message)
                      (rt-ports/shout! "hive-emacs" "progress" message))
          :directory-exists-fn spawn-dir/*directory?*})))
    (catch Exception e
      (log/warn "cider orphan reaper failed; spawn continues"
                {:error (ex-message e)}))))

(defn- ensure-ready-to-spawn
  "Reap orphaned owned sessions, then answer the RAM gate's refusal or nil.
   A bare, uninitialized addon (no gate installed) skips both, so it makes
   no extra Emacs call."
  [project-dir params]
  (when (or *reap-fn* (admission/enabled?))
    (reap-orphaned!))
  (ram-gate-refusal project-dir params))

(defn- spawn-session-internal
  "Auto-connect spawn: name (+ optional project-dir), heap capped at 2g so an
   unattended JVM cannot take the host. With a project-dir the launch composes
   the :dev/:test/:nrepl aliases its deps.edn declares, as handle-spawn does.
   Returns true on success."
  ([session-name] (spawn-session-internal session-name nil))
  ([session-name project-dir]
   (let [elisp (el/require-and-call-plist-json
                 'hive-mcp-cider 'hive-mcp-cider-spawn-session-from-plist
                 {:name session-name :project-dir project-dir :extra-args ["-J-Xmx2g"]
                  :aliases (when project-dir
                             (alias-compose/for-project project-dir nil nil))})
         {:keys [success]} (*eval-fn* elisp)]
     success)))

(def ^:private session-ready-poll-ms
  "Interval between readiness polls, in milliseconds."
  500)

(def ^:private session-ready-max-attempts
  "Readiness polls allowed before a spawned session is reported not ready.
   120 polls x 500ms = a 60s budget, which must cover a cold JVM nREPL boot."
  120)

(defn- wait-for-session-ready
  "Poll until the named session reports connected.
   Returns :ready, :timeout, or {:blocked paragraph} as soon as Emacs is found
   waiting on an impeding prompt: no amount of polling connects a session
   whose jack-in is stuck at a question, so the budget is not spent on it.
   Polls at `session-ready-poll-ms` intervals, at most `max-attempts` times."
  [session-name max-attempts]
  (loop [attempt 0]
    (if (>= attempt max-attempts)
      :timeout
      (let [r (list-sessions*)]
        (cond
          (and (result/ok? r)
               (some (fn [s]
                       (and (= session-name (:name s))
                            (= "connected" (:status s))))
                     (:ok r)))
          :ready

          :else
          (if-let [prompt (waiting-prompt)]
            {:blocked prompt}
            (do (Thread/sleep session-ready-poll-ms)
                (recur (inc attempt)))))))))

(defn- spawn-and-wait*
  "Spawn a session and wait for readiness. Admission precedes the launch."
  ([session-name project-dir] (spawn-and-wait* session-name project-dir nil))
  ([session-name project-dir request-params]
   (if-let [refusal (ensure-ready-to-spawn project-dir request-params)]
     refusal
     (if (spawn-session-internal session-name project-dir)
       (let [readiness (wait-for-session-ready session-name session-ready-max-attempts)]
         (cond
           (= :ready readiness) (result/ok session-name)
           (:blocked readiness)
           (result/err :cider/blocked-on-prompt
                       {:message (str "Spawned session '" session-name "' is not connected: "
                                      "Emacs is waiting for input.\n" (:blocked readiness))})
           :else
           (result/err :cider/session-timeout
                       {:message (str "Spawned session '" session-name "' but it was not connected within "
                                      (quot (* session-ready-poll-ms session-ready-max-attempts) 1000)
                                      "s. It may still be starting; check with `code cider sessions`.")})))
       (result/err :cider/spawn-failed
                   {:message (cond-> (str "Failed to spawn session '" session-name "'")
                               (waiting-prompt) (str ".\n" (waiting-prompt)))})))))

(defn- ensure-connected*
  "Ensure CIDER is connected, auto-spawning a session if needed."
  ([] (ensure-connected* nil nil))
  ([project-dir] (ensure-connected* project-dir nil))
  ([project-dir request-params]
   (log/debug "ensure-cider-connected: checking sessions" {:project-dir project-dir})
   (result/let-ok [sessions (list-sessions*)]
                  (if-let [session (find-connected-session sessions project-dir)]
                    (result/ok session)
                    (if project-dir
                      (let [auto-name (str "auto-" (Integer/toHexString
                                                    (.hashCode ^String project-dir)))]
                        (log/info "ensure-cider-connected: spawning session"
                                  {:name auto-name :project-dir project-dir})
                        (spawn-and-wait* auto-name project-dir request-params))
                      (let [fallback-dir (result/rescue nil (ec/project-root))]
                        (log/info "ensure-cider-connected: spawning 'auto' (legacy)"
                                  {:project-dir fallback-dir})
                        (spawn-and-wait* "auto" fallback-dir request-params)))))))

(defn- with-auto-connect*
  "Execute eval-thunk with auto-connect retry on 'not connected' errors."
  ([eval-thunk] (with-auto-connect* eval-thunk nil nil))
  ([eval-thunk project-dir] (with-auto-connect* eval-thunk project-dir nil))
  ([eval-thunk project-dir request-params]
   (let [r (eval-thunk)]
     (if (result/ok? r)
       r
       (if (cider-not-connected-error? (:message r))
         (result/let-ok [session (ensure-connected* project-dir request-params)]
                        (log/info "with-auto-connect: reconnected via session" session)
                        (eval-thunk))
         r)))))

(defn ensure-connected
  "ICiderPort auto-connect verb: the name of a connected session for
   PROJECT-DIR, spawning one when none is connected. Nil PROJECT-DIR falls
   back to the daemon's project root. Throws ex-info on failure."
  [project-dir]
  (let [r (ensure-connected* project-dir)]
    (if (result/ok? r)
      (:ok r)
      (throw (ex-info (or (:message r) "cider auto-connect failed") r)))))

;;; =============================================================================
;;; Port routing: an eval that names an nREPL goes to that nREPL
;;; =============================================================================

(defn- ensure-port-session*
  "Result with the name of a connected session on PORT. Reuses one that is
   connected, else connects to the nREPL listening there as port-<n>. It
   never spawns: the port names a server that already exists, and a spawn
   would start a second JVM beside it."
  [{:keys [port] :as named} directory]
  (result/let-ok [sessions (list-sessions*)]
                 (if-let [session (eval-port/session-on-port sessions port)]
                   (result/ok session)
                   (let [name  (str "port-" port)
                         elisp (el/require-and-call-json
                                 'hive-mcp-cider 'hive-mcp-cider-connect-session
                                 name "localhost" port "clj" nil directory)
                         {:keys [success error]} (*eval-fn* elisp 20000)]
                     (if-not success
                       (eval-port/unreachable named (str "connect failed: " error))
                       (result/let-ok [after (list-sessions*)]
                                      (if-let [session (eval-port/session-on-port after port)]
                                        (result/ok session)
                                        (eval-port/unreachable
                                         named (str "session " name " is "
                                                    (eval-port/session-state after name))))))))))

(def ^:dynamic *direct-eval-fn*
  "Direct nREPL boundary: (f port code opts) -> Result, opts {:timeout-ms n}.
   An eval that names a port runs here, from this JVM over a socket, so a busy
   Emacs (every emacsclient call timing out at the client default) cannot fail
   it. Tests bind a stub or a real in-process nREPL."
  (fn [port code opts] (direct-eval/eval-on-port port code opts)))

(defn- eval-on-named-port
  "Result of CODE in the nREPL on PORT (a resolved {:port :source}). Direct
   over nREPL first; only when nothing answered the port directly does it fall
   back to the Emacs session route (ensure-port-session* + IN-SESSION), whose
   error then names the port, its source and the resolution order."
  [{:keys [port] :as named} code timeout-s directory in-session]
  (let [r (*direct-eval-fn* port code {:timeout-ms (* 1000 (or timeout-s 60))})]
    (if (= :cider/port-unreachable (:error r))
      (result/let-ok [session (ensure-port-session* named directory)]
                     (in-session session))
      r)))

;;; =============================================================================
;;; Eval handlers
;;; =============================================================================

(defn- handle-eval-common
  "Shared eval path: directory resolution (param, then request-context cwd),
   then the nREPL it names (`eval-port/resolve-port`), connected to and never
   spawned beside; else project-scoped routing that spawns auto-<hash>; with
   no directory, the legacy default connection. mode: silent or explicit."
  [params mode]
  (let [{:keys [code timeout]} params
        directory (or (:directory params)
                      (:project_dir params)
                      (current-directory))
        nrepl-timeout (or timeout 60)
        ec-timeout-ms (+ (* nrepl-timeout 1000) 2000)
        in-session (fn [session]
                     (elisp->result
                       (el/require-and-call-text
                         'hive-mcp-cider 'hive-mcp-cider-eval-in-session
                         session code (or timeout nil))
                       ec-timeout-ms))
        elisp-fn (fn [code]
                   (if (= mode "explicit")
                     (el/require-and-call-text 'hive-mcp-cider 'hive-mcp-cider-eval-explicit code)
                     (el/require-and-call-text 'hive-mcp-cider 'hive-mcp-cider-eval-silent code (or timeout nil))))]
    (result->mcp
     (try-result :cider/eval-failed
                 (fn []
                   (binding [ec/*max-timeout-ms* (max ec/*max-timeout-ms* ec-timeout-ms)]
                     (result/let-ok [port (eval-port/resolve-port params directory)]
                                    (cond
                                      port
                                      (eval-on-named-port port code timeout directory in-session)

                                      directory
                                      (let [r (ensure-connected* directory params)]
                                        (if (result/ok? r)
                                          (in-session (:ok r))
                                          (update r :message
                                                  #(str "no port param and no " directory
                                                        "/.nrepl-port, so eval looked for this directory's auto-<hash> session: "
                                                        % " Resolution order: " eval-port/order))))

                                      :else
                                      (with-auto-connect*
                                        (fn [] (elisp->result (elisp-fn code) ec-timeout-ms))
                                        nil)))))))))

(defn resolve-named-session
  "Result: ok SESSION-NAME only when SESSIONS (the registry listing) holds a
   session of that name AND it is connected. Never substitutes another session.

   A name the registry holds but that cannot receive an eval — `starting`,
   `connecting`, `error` or `stale` — is :cider/session-starting, naming its
   status and any recorded reason. Friction 20261119013041-350cf1d5: a ling
   evaluated straight after a spawn, while the session was still starting.
   0750b2c stopped the name being dropped (which sent the eval to the live
   host JVM); without this, the name reaches a session that cannot take it.
   Only `connected` may be evaluated in.

   A name the registry does not hold at all is :cider/unknown-session, whose
   message names every known session."
  [sessions session-name]
  (if-let [entry (some #(when (= session-name (:name %)) %) sessions)]
    (if (= "connected" (:status entry))
      (result/ok session-name)
      (result/err :cider/session-starting
                  {:message (str "CIDER session '" session-name "' is "
                                 (:status entry) ", not connected"
                                 (when-let [reason (:reason entry)]
                                   (str " — " reason))
                                 "; refusing to evaluate in it. Wait for it to connect "
                                 "(`code cider sessions` reports when) and retry.")}))
    (let [known (sort (keep :name sessions))]
      (result/err :cider/unknown-session
                  {:message (str "Unknown CIDER session '" session-name "'; refusing to use "
                                 "any other connection. Known sessions: "
                                 (if (seq known) (str/join ", " known) "(none)")
                                 ". Spawn it with `code cider spawn` or list with `code cider sessions`.")}))))

(defn- in-named-session
  "Result of (F session-name) once the registry confirms SESSION-NAME resolves;
   :cider/unknown-session otherwise, with F never called.

   The registry listing runs under the caller's bound TIMEOUT-MS (nil: the
   client default), not the 5 s client default: friction 20261119234502
   saw an eval given timeout_ms 15000 answer \"timed out after 5000ms\"
   from this listing. A listing that times out says it was the listing, so
   the caller knows the eval itself was never sent."
  ([session-name f] (in-named-session session-name nil f))
  ([session-name timeout-ms f]
   (let [sessions (list-sessions* timeout-ms)]
     (if (and (result/err? sessions) (:timed-out sessions))
       (update sessions :message
               #(str "Listing the CIDER session registry (to resolve '" session-name
                     "') timed out; the eval was not sent. " %))
       (result/let-ok [sessions sessions
                       session (resolve-named-session sessions session-name)]
                      (f session))))))

(defn listing-timeout-ms
  "The bound for the registry listing a named-session eval runs first: the
   caller's timeout_ms, else its timeout (seconds), else nil (the client
   default). Pure."
  [{:keys [timeout timeout_ms]}]
  (let [ms (cond-> timeout_ms (string? timeout_ms) parse-long)
        s  (cond-> timeout (string? timeout) parse-long)]
    (cond
      (and (number? ms) (pos? ms)) (long ms)
      (and (number? s) (pos? s))   (long (* 1000 s))
      :else nil)))

(defn- eval-in-named-session
  "Evaluate CODE in the session called SESSION-NAME and nowhere else. An
   unknown name is refused before any eval is sent. The registry listing
   that resolves the name honours the caller's bound (`listing-timeout-ms`)."
  [session-name {:keys [code timeout] :as params}]
  (let [ec-timeout-ms (+ (* (or timeout 60) 1000) 2000)
        listing-ms (listing-timeout-ms params)]
    (result->mcp
     (try-result :cider/eval-failed
                 (fn []
                   (binding [ec/*max-timeout-ms* (max ec/*max-timeout-ms* ec-timeout-ms
                                                      (or listing-ms 0))]
                     (in-named-session
                      session-name
                      listing-ms
                      (fn [session]
                        (elisp->result
                          (el/require-and-call-text
                            'hive-mcp-cider 'hive-mcp-cider-eval-in-session
                            session code (or timeout nil))
                          ec-timeout-ms)))))))))

(defn handle-eval
  "Evaluate Clojure code via CIDER. mode selects silent (default) or explicit;
   session_name (or name, the spawn's word for it, or session) routes to a
   named session instead, refusing an unknown name."
  [{:keys [mode] :as params}]
  (if-let [session (named-session params)]
    (eval-in-named-session session params)
    (handle-eval-common params (or mode "silent"))))

(defn handle-eval-session
  "The eval-session verb: evaluate in a NAMED session, given as session_name
   name or session. A missing name is refused; there is no default connection
   here."
  [params]
  (if-let [session (named-session params)]
    (eval-in-named-session session params)
    (tool/mcp-error "Error: eval-session requires 'session_name' (or 'name') naming a spawned or connected session")))

;;; =============================================================================
;;; Introspection handlers
;;; =============================================================================

(defn handle-status
  "Get CIDER connection status."
  [_]
  (handle-elisp :cider/status-failed
                (el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-status)))

(def ^:private native-repl-types
  "REPL types the bridge introspects in Emacs itself rather than over nREPL."
  ["cljel"])

(defn- bounded-introspection
  "Result of VERB with REPL-PARAMS run through the bounded nREPL boundary at
   TARGET, decoded into the verb's usual JSON. FALLBACK (a thunk returning a
   Result) serves the verb when the boundary refuses the target's REPL type."
  [verb repl-params target fallback]
  (let [r (binding [repl/*eval-fn* (fn [elisp timeout-ms] (*eval-fn* elisp timeout-ms))]
            (repl/run {:req/verb verb
                       :req/backend :cider
                       :req/params repl-params
                       :req/target target}))]
    (if (result/ok? r)
      (let [decoded (intro/outcome verb repl-params (:value (:ok r)))]
        (if (= :cider/refused (:error decoded))
          (fallback)
          decoded))
      (result/err :cider/introspection-failed
                  {:message (or (:fail/message r) (:message r) (str (:error r)))}))))

(defn- handle-introspection
  "Serve introspection VERB with REPL-PARAMS under CATEGORY.

   Clojure REPLs answer through the bounded nREPL boundary. A cljel REPL, whose
   symbols live in Emacs, is answered by the bridge (BUILD session-or-nil). A
   non-blank SESSION-NAME must resolve in the registry first, else the call is
   refused with :cider/unknown-session and nothing is sent; a blank one
   targets the current connection."
  [category verb repl-params session-name build]
  (result->mcp
   (try-result category
               (fn []
                 (if-let [session (session-arg session-name)]
                   (result/let-ok [sessions (list-sessions*)
                                   resolved (resolve-named-session sessions session)]
                                  (let [entry (first (filter #(= resolved (:name %)) sessions))
                                        bridge #(elisp->result (build resolved))]
                                    (if (or (some #{(str (:repl-type entry))} native-repl-types)
                                            (str/blank? (:cider-buffer entry)))
                                      (bridge)
                                      (bounded-introspection verb repl-params
                                                             {:target/buffer (:cider-buffer entry)}
                                                             bridge))))
                   (bounded-introspection verb repl-params
                                          {:target/refuse-repl-types native-repl-types}
                                          #(elisp->result (build nil))))))))

(defn handle-doc
  "Docstring for a symbol, inside SESSION_NAME's REPL when given."
  [{:keys [symbol session_name]}]
  (handle-introspection :cider/doc-failed :doc {:symbol symbol} session_name
                        #(el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-doc
                                                   symbol %)))

(defn handle-info
  "Full semantic info for a symbol, inside SESSION_NAME's REPL when given."
  [{:keys [symbol session_name]}]
  (handle-introspection :cider/info-failed :info {:symbol symbol} session_name
                        #(el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-info
                                                   symbol %)))

(defn handle-complete
  "Completions for a prefix, inside SESSION_NAME's REPL when given."
  [{:keys [prefix session_name]}]
  (handle-introspection :cider/complete-failed :complete {:prefix prefix} session_name
                        #(el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-complete
                                                   prefix %)))

(defn handle-apropos
  "Search symbols matching a pattern, inside SESSION_NAME's REPL when given."
  [{:keys [pattern search_docs session_name]}]
  (handle-introspection :cider/apropos-failed :apropos
                        {:pattern pattern :search-docs (boolean search_docs)} session_name
                        #(el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-apropos
                                                   pattern (boolean search_docs) %)))


;;; =============================================================================
;;; Session lifecycle handlers
;;; =============================================================================

(def schema-params
  "The addon-contributed `code` schema params for the whole :cider subtree —
   core's `code` tool advertises no cider keys of its own."
  {"code" {:type "string"
           :description "eval: Clojure code to evaluate"}
   "mode" {:type "string"
           :enum ["silent" "explicit"]
           :description "eval: 'silent' (default) or 'explicit' (shows in REPL buffer)"}
   "timeout" {:type "integer"
              :description "eval: timeout in seconds (default: 60)"}
   "symbol" {:type "string"
             :description "doc/info: symbol name to look up"}
   "prefix" {:type "string"
             :description "complete: prefix to complete"}
   "pattern" {:type "string"
              :description "apropos: regex pattern to search"}
   "search_docs" {:type "boolean"
                  :description "apropos: also search docstrings"}
   "session_name" {:type "string"
                   :description "Named session to target: eval routes code there; spawn/connect/kill-session accept it as an alias of name; doc/info/complete/apropos introspect inside that session's REPL (a cljel session resolves symbols in Emacs, not in the Clojure host). Omit for the current connection."}
   "name" {:type "string"
           :description "spawn/connect/kill-session: session name (alias: session_name)"}
   "host" {:type "string"
           :description "connect: nREPL host (default: localhost)"}
   "port" {:type "integer"
           :description "connect: nREPL port; spawn: explicit port; eval: the nREPL to evaluate in, connected to and never spawned beside. Eval order: port, then <project_dir>/.nrepl-port, then the project's auto-<hash> session."}
   "project_dir" {:type "string"
                  :description "spawn: required nREPL root (`directory` is accepted as an alias; a path that is not an existing directory is refused). Pass the worktree path explicitly; no cwd fallback. connect: labels the REPL buffer, for a session whose project differs from the caller's. eval: its .nrepl-port names the nREPL when no port is given; without one, routes to that project's nREPL session (spawning auto-<hash> if none)."}
   "agent_id" {:type "string"
               :description "spawn/connect: agent ID to link the session"}
   "repl_type" {:type "string"
                :enum ["clj" "cljs" "cljel" "cljw" "cljrs"]
                :description "spawn/connect: REPL type: clj (default), cljs (shadow-cljs), cljel (ClojureElisp), cljw (ClojureWasm native binary), or cljrs (clojurust native binary). cljw/cljrs launch their own `<bin> nrepl --port N' and connect as a plain clj-protocol nREPL (no upgrade); the JVM-only spawn options (extra_args/aliases/extra_deps/middleware) do not apply."}
   "extra_args" {:type "array"
                 :items {:type "string"}
                 :description "spawn only: raw clojure CLI args spliced after -Sdeps and before the -M flag (e.g. [\"-Srepro\"] or JVM opts like [\"-J-Xmx4g\"]). A raw -Sdeps here REPLACES the merged one — use extra_deps to layer instead. Everything after -M is main-opts, so CLI opts must go here."}
   "aliases" {:type "array"
              :items {:type "string"}
              :description "spawn only: bare CLI alias names selecting the -M flag for this spawn (e.g. [\"test\"] -> -M:test). Overrides the daemon-wide launch-aliases defcustom."}
   "extra_deps" {:anyOf [{:type "object"} {:type "array" :items {:type "string"}}]
                 :description "spawn only: deps map (JSON object) or array of EDN map strings, e.g. [\"{:deps {io.github.org/lib {:local/root \\\"../lib\\\"}}}\"], deep-merged into the built-in -Sdeps after local.deps.edn. Pass the file's CONTENTS, not a shell form. An entry for a library the project's :deps or a launch alias already pins REPLACES that coordinate (the entry's :deps are also set as :override-deps of the launch aliases)."}
   "middleware" {:type "array"
                 :items {:type "string"}
                 :description "spawn only: nREPL middleware symbol strings appended to the built-in list (e.g. [\"refactor-nrepl.middleware/wrap-refactor\"])."}})

(def repl-schema-params
  "Params the backend-translation layer adds to the :cider subtree.

   Kept separate from `schema-params` so the CIDER surface and the
   transport-agnostic surface stay legible apart."
  {"backend" {:type "string"
              :description "Transport to serve this verb: 'cider' (default, nREPL) or 'slynk' (a Common Lisp image over SLY). Registered backends beyond these two are served too."}
   "lang" {:type "string"
           :enum ["cl" "clojure"]
           :description "eval on a slynk backend: 'cl' (default) evaluates the form as Common Lisp; 'clojure' evaluates Clojure source, binding the Cloture readtable and compiling."}
   "package" {:type "string"
              :description "complete on a slynk backend: package to complete in (default COMMON-LISP-USER)."}
   "form" {:type "string"
           :description "inspect on a slynk backend: source of the form to inspect."}
   "level" {:type "integer"
            :description "restart on a slynk backend: the debugger level to act on."}
   "n" {:type "integer"
        :description "restart on a slynk backend: index of the restart to invoke."}
   "filename" {:type "string"
               :description "load-file: path of the file to load."}})

(def ^:private repl-param-keys
  "MCP param name -> the translation layer's param key."
  {:code :code :symbol :symbol :prefix :prefix :pattern :pattern
   :package :package :form :form :level :level :n :n :filename :filename})

(defn- repl-request-params
  "PARAMS projected onto the translation layer's vocabulary, dropping blanks so
   an omitted MCP string does not shadow an op's default."
  [params]
  (reduce-kv (fn [acc mcp-key repl-key]
               (let [v (get params mcp-key)]
                 (if (or (nil? v) (and (string? v) (str/blank? v)))
                   acc
                   (assoc acc repl-key v))))
             {}
             repl-param-keys))

(defn- via-backend
  "Wrap CIDER-HANDLER so a non-cider :backend is served by the translation
   layer instead.

   The elisp boundary is injected rather than referenced, so the translation
   layer never names this namespace."
  [verb cider-handler]
  (fn [params]
    (let [backend (some-> params :backend not-empty keyword)]
      (if (or (nil? backend) (= :cider backend))
        (cider-handler params)
        (result->mcp
         (try-result :cider/backend-failed
                     (fn []
                       (binding [repl/*eval-fn* (fn [elisp timeout-ms]
                                                  (*eval-fn* elisp timeout-ms))]
                         (repl/run
                          (cond-> {:req/verb verb
                                   :req/backend backend
                                   :req/params (repl-request-params params)}
                            (not-empty (:lang params))
                            (assoc :req/lang (keyword (:lang params)))))))))))))

(defn- backend-only
  "A verb CIDER does not serve. Names the backends that do, rather than
   reporting only that this one will not."
  [verb]
  (fn [_params]
    (let [serving (->> (repl-profile/backends)
                       (remove #{:cider})
                       (filter #(repl-profile/supports? % verb))
                       sort
                       (map name))]
      (tool/mcp-error
       (str "Error: :cider does not serve " verb
            (if (seq serving)
              (str "; backends that do: " (str/join ", " serving)
                   " (pass backend=" (first serving) ")")
              "; no registered backend serves it"))))))

(defn spawn-list-param
  "A spawn list param as a vector of non-blank strings, or nil when empty.
   A sequential passes through, and so does a string holding a JSON array's
   text (`list-param/json-array-text`). Any other lone string is ONE entry,
   except under SPLIT-RE, which splits it (aliases given as \"dev,test\" or
   \":dev:test\")."
  ([v] (spawn-list-param v nil))
  ([v split-re]
   (let [decoded (list-param/json-array-text v)
         entries (cond
                   (nil? v) nil
                   decoded (map str decoded)
                   (string? v) (if split-re (str/split v split-re) [v])
                   (sequential? v) (map str v)
                   :else [(str v)])
         kept (vec (remove str/blank? entries))]
     (when (seq kept) kept))))

(defn- deps-map->edn
  "A JSON deps map as EDN data: keys under :deps become symbols, every other
   key a keyword."
  [m parent]
  (into {}
        (map (fn [[k value]]
               (let [key (if (= parent :deps)
                           (symbol (str/replace (str k) #"^:" ""))
                           (keyword (str/replace (str k) #"^:" "")))]
                 [key (if (map? value) (deps-map->edn value key) value)])))
        m))

(defn- override-layer
  "An EDN string pinning the :deps of the deps map EDN-STR as :override-deps
   of every alias in ALIASES, or nil. The project's own :deps are replaced by
   -Sdeps :deps, but an alias that pins the same library in :extra-deps wins
   over both; :override-deps of the selected aliases is the one place that
   beats it. nil when EDN-STR has no :deps, is not EDN, or no alias is
   selected."
  [edn-str aliases]
  (let [deps (try (:deps (edn/read-string edn-str)) (catch Exception _ nil))]
    (when (and (map? deps) (seq deps) (seq aliases))
      (binding [*print-namespace-maps* false]
        (pr-str {:aliases (into {}
                                (map (fn [a] [(keyword (str/replace (str a) #"^:" ""))
                                              {:override-deps deps}]))
                                aliases)})))))

(defn extra-deps-param
  "The EDN strings handed to the launch as extra deps: a JSON deps map is
   converted to one EDN string, existing EDN strings are kept. With ALIASES
   (the launch aliases), each entry that names :deps is followed by a layer
   making those coordinates :override-deps of the aliases, so an extra_deps
   entry replaces a coordinate the project's alias pins too."
  ([v] (extra-deps-param v nil))
  ([v aliases]
   (let [base (if (map? v)
                [(binding [*print-namespace-maps* false]
                   (pr-str (deps-map->edn v nil)))]
                (spawn-list-param v))
         layers (keep #(override-layer % aliases) base)]
     (when (seq base)
       (vec (concat base layers))))))

(def ^:private spawn-timeout-hint
  (str "\nEmacs did not answer in time; it may be busy in a synchronous call."
       " The spawn may still be starting, so its outcome will arrive as the"
       " ---CIDER-SPAWN--- block. Do not respawn under the same name."))

(defn watch-timed-out-spawn
  "Railway step over a spawn Result's err. An emacsclient timeout is not a
   failed spawn: Emacs may still run it. Watch ACK, owned by OWNER, so the
   outcome is reported, and say so in the message. Any other Result passes
   through untouched."
  ([eval-fn ack r] (watch-timed-out-spawn eval-fn nil ack r))
  ([eval-fn owner ack r]
   (if (and (result/err? r) (:timed-out r))
     (do (spawn/watch-spawn! eval-fn owner ack)
         (update r :message str spawn-timeout-hint))
     r)))

(defn handle-spawn
  "Spawn a new named CIDER session. Before Emacs receives a launch request,
   reap owned JVMs of deleted projects and enforce the configured MemAvailable
   floor. A refusal returns structured :error/:connected_sessions fields."
  [{:keys [name agent_id repl_type port extra_args aliases extra_deps middleware] :as params}]
  (log/info "cider-spawn" {:name name :repl_type repl_type :agent_id agent_id :port port
                           :aliases aliases})
  (let [dir (spawn-dir/resolve-dir params)
        project_dir (:ok dir)
        launch-aliases (when project_dir
                         (alias-compose/for-project
                           project_dir (spawn-list-param aliases #"[,:\s]+") repl_type))
        heap-args (heap/pair-heap-args
                    (if project_dir
                      (heap-cap/for-project project_dir repl_type
                                            (spawn-list-param extra_args)
                                            launch-aliases)
                      (spawn-list-param extra_args)))
        admission (when (and (not (str/blank? name))
                             (result/ok? dir)
                             (not (:error heap-args)))
                    (ensure-ready-to-spawn project_dir params))]
    (cond
      (str/blank? name) (tool/mcp-error "Error: spawn requires a non-blank 'name'")
      (result/err? dir) (result->mcp dir)
      (:error heap-args) (tool/mcp-error (:error heap-args))
      admission (result->mcp admission)
      :else
      (let [owner (:_caller_id params)
            port  (cond-> port (string? port) parse-long)
            elisp (el/require-and-call-plist-json
                    'hive-mcp-cider 'hive-mcp-cider-spawn-session-from-plist
                    {:name       name
                     :repl-type  (when repl_type (symbol repl_type))
                     :port       port
                     :project-dir project_dir
                     :agent-id   agent_id
                     :owner-id   owner
                     :extra-args (:ok heap-args)
                     :aliases    launch-aliases
                     :extra-deps (extra-deps-param extra_deps launch-aliases)
                     :middleware (spawn-list-param middleware)})
            ack {:name name :port port :repl-type (or repl_type "clj")
                 :project-dir project_dir}]
        (result->mcp
         (-> (try-result :cider/spawn-failed #(elisp->result elisp nil))
             (result/map-ok (partial spawn/watch-spawn! *eval-fn* owner))
             (->> (watch-timed-out-spawn *eval-fn* owner ack))
             with-waiting-prompt))))))

(defn handle-connect
  "Connect to an existing nREPL server as a named session.
   project_dir labels the REPL buffer for cross-project sessions."
  [{:keys [name host port repl_type agent_id project_dir]}]
  (if (or (str/blank? name) (nil? port))
    (tool/mcp-error "Error: connect requires 'name' and 'port'")
    (let [port (cond-> port (string? port) parse-long)]
      (result->mcp
       (try-result :cider/connect-failed
                   (fn []
                     (let [elisp (el/require-and-call-json
                                   'hive-mcp-cider 'hive-mcp-cider-connect-session
                                   name (or host "localhost") port
                                   (or repl_type "clj") agent_id project_dir)
                           {:keys [success result error]} (*eval-fn* elisp 20000)]
                       (if success
                         (result/ok result)
                         (result/err :cider/elisp-failed {:message (str error)})))))))))

(defn handle-liveness
  "The Emacs liveness verdict as data: breaker state, pid, cause (gc-thrash,
   busy, down), share of wall time in GC between the last good probes and
   seconds since the last good probe. Probes first when the cached result
   is older than 10 s; never waits more than the 3 s probe timeout."
  [_]
  (liveness/check!)
  (tool/mcp-success
   (json/write-str (or (liveness/status)
                       {:state "disarmed"
                        :note "hive-emacs initialized without the liveness gate"}))))

(defn handle-reap
  "Reap only addon-owned JVM sessions whose project-dir no longer exists."
  [_]
  (tool/mcp-success (reap-orphaned!)))

(defn handle-sessions
  "List all active CIDER sessions with their status and ports."
  [_]
  (handle-elisp :cider/list-sessions-failed
                (el/require-and-call-json 'hive-mcp-cider 'hive-mcp-cider-list-sessions)))

(defn handle-kill-session
  "Kill a specific named session. Blank name errors; elisp errors surface."
  [{:keys [session_name]}]
  (if (str/blank? session_name)
    (tool/mcp-error "Error: kill-session requires a non-blank 'session_name'")
    (result->mcp
     (try-result :cider/kill-session-failed
                 (fn []
                   (let [r (elisp->result
                             (el/require-and-call 'hive-mcp-cider 'hive-mcp-cider-kill-session session_name))]
                     ;; Emacs not answering is not the session's death: fall back
                     ;; to the one pid that provably is this session's JVM.
                     (if (and (result/err? r) (kill-fallback/emacs-unreachable? r))
                       (let [fb (kill-fallback/kill! session_name)]
                         (if (result/ok? fb)
                           fb
                           (update r :message str
                                   "\nPid fallback refused: " (:message fb))))
                       r)))))))

(defn handle-kill-all
  "Kill all CIDER sessions."
  [_]
  (result->mcp
   (try-result :cider/kill-all-failed
               (fn []
                 (elisp->result
                   (el/require-and-call 'hive-mcp-cider 'hive-mcp-cider-kill-all-sessions))))))

;;; =============================================================================
;;; Subtree + contribution
;;; =============================================================================

(def handlers
  "The addon-owned :cider verb tree for the `code` composite tool.

   Verbs in the first group belong to the transport-agnostic vocabulary: a
   :backend param selects which registered transport serves them, defaulting to
   CIDER. Session lifecycle stays CIDER-only — an nREPL session and a SLY
   connection are not the same object. eval-session only ever evaluates in the
   session it names."
  (merge
   (into {}
         (map (fn [[verb h]] [verb (via-backend verb h)]))
         {:eval     handle-eval
          :doc      handle-doc
          :info     handle-info
          :complete handle-complete
          :apropos  handle-apropos
          :status   handle-status})
   {:load-file (via-backend :load-file (backend-only :load-file))
    :inspect   (via-backend :inspect (backend-only :inspect))
    :restart   (via-backend :restart (backend-only :restart))}
   {:spawn        handle-spawn
    :liveness     handle-liveness
    :reap         handle-reap
    :connect      handle-connect
    :sessions     handle-sessions
    :kill-session handle-kill-session
    :kill-all     handle-kill-all
    :eval-session handle-eval-session}
   ;; deprecated alias (core parity)
   {:eval-explicit (fn [params] (handle-eval (assoc params :mode "explicit")))}))

(defn- subdomain-handler
  "Strip the \"<subdomain> \" prefix off :command before calling INNER.
   Session identity accepts :session_name, :name or :session throughout CIDER."
  [subdomain-name inner]
  (fn [params]
    (let [full   (str (:command params))
          prefix (str subdomain-name " ")
          session (named-session params)]
      (inner (cond-> (assoc params :command (if (str/starts-with? full prefix)
                                              (subs full (count prefix))
                                              full))
               session (assoc :name session :session_name session))))))

(def handle-cider-subdomain
  "Entry point contributed to `code` under \"cider\": strips the prefix and
   dispatches into the addon's verb tree."
  (subdomain-handler "cider" (tool/make-cli-handler handlers)))

(def commands
  "Command contribution map for the host's :extension/contribute-commands!
   runtime port."
  {"cider" {:handler     handle-cider-subdomain
            :params      (merge schema-params repl-schema-params)
            :description (str "REPL operations (hive.emacs addon). Verbs: eval (silent|explicit), doc, info, "
                              "complete, apropos, status, load-file, inspect, restart, spawn "
                              "(extra_args/aliases/extra_deps/middleware; local.deps.edn auto-detected), "
                              "reap, connect, sessions, kill-session, kill-all, eval-session (session_name or name; "
                              "an unknown session is refused, never replaced by the default connection). "
                              "backend selects the transport for the verb group above: cider (default, nREPL) "
                              "or slynk (a Common Lisp image over SLY); inspect and restart are slynk-only, "
                              "and session lifecycle is cider-only.")}})

(defn contribute!
  "Register the :cider subtree into the host's `code` composite tool and the
   EmacsCiderPort into the hive-spi cider registry. RUNTIME-PORTS is the
   host-injected port vocabulary (:extension/contribute-commands!). Returns
   true when the subtree reached the host, false when no port was injected.
   Idempotent."
  [runtime-ports]
  (when-let [register (result/rescue nil (requiring-resolve 'hive-emacs.cider.port/register!))]
    (register))
  (if-let [contribute (:extension/contribute-commands! runtime-ports)]
    (do (contribute "code" "hive.emacs" commands)
        (log/info "hive-emacs: contributed :cider subtree to `code`"
                  {:verbs (keys handlers)})
        true)
    false))

(defn retract!
  "Retract the addon's `code` contributions and the cider port. No-op outside
   a live host."
  [runtime-ports]
  (when-let [retract (:extension/retract-contributions! runtime-ports)]
    (retract "hive.emacs"))
  (when-let [unregister (result/rescue nil (requiring-resolve 'hive-emacs.cider.port/unregister!))]
    (unregister))
  nil)
