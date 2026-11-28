(ns hive-emacs.tools.cider-starting-refusal-test
  "Card 20261119020444-1257b707, friction 20261119013041-350cf1d5.

   The incident: a ling spawned session \"human-use\" (registered, status
   `starting`) and ran `code cider eval session=human-use` immediately. The
   eval reached the LIVE hive-mcp JVM.

   `0750b2c` fixed the *spelling* (`session` was dropped, so the eval fell
   through to the default connection). It did NOT fix the *starting* case: a
   name that IS registered, but not yet `connected`.

   These tests pin the required contract: an explicitly named session that is
   still starting is refused with a typed error, and ZERO messages are sent to
   the implicit default connection. Normal connected-named and explicitly
   unnamed behaviour are retained.

   Harness: the only host effect is the elisp boundary, injected via
   cider/*eval-fn*. The registry stub below answers list-sessions with a real
   status vocabulary (starting / connecting / connected / error / stale) and
   records every elisp form so a test can assert which connection, if any,
   received work."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-emacs.tools.cider :as cider]))

;;; =============================================================================
;;; Registry stub with a real status vocabulary
;;; =============================================================================

(defn- session-json
  "One registry row as the bridge's list-sessions JSON."
  [{:keys [name status repl-type cider-buffer project-dir]}]
  (str "{\"name\":\"" name "\""
       ",\"status\":\"" (or status "connected") "\""
       ",\"repl-type\":\"" (or repl-type "clj") "\""
       (when cider-buffer (str ",\"cider-buffer\":\"" cider-buffer "\""))
       (when project-dir (str ",\"project-dir\":\"" project-dir "\""))
       "}"))

(defn- starting-harness
  "A stub *eval-fn* over a registry of ROWS (maps).

   Records three distinct kinds of traffic in :traffic:
     [:list]                       a registry listing
     [:named <session>]            an eval addressed to a named session
     [:default]                    an eval on the IMPLICIT default connection
                                   (eval-silent / eval-explicit) -- the exact
                                   fallback the incident produced
   and every raw elisp form in :forms."
  [rows]
  (let [traffic (atom [])
        forms (atom [])
        listing (str "[" (str/join "," (map session-json rows)) "]")
        respond (fn [code]
                  (swap! forms conj code)
                  (cond
                    (str/includes? code "hive-mcp-cider-list-sessions")
                    (do (swap! traffic conj [:list])
                        {:success true :result listing})

                    ;; A named-session eval: the bridge refuses a non-connected
                    ;; session itself, but the MCP layer must never send it.
                    (str/includes? code "hive-mcp-cider-eval-in-session")
                    (let [target (second (re-find #"hive-mcp-cider-eval-in-session\s+\"([^\"]+)\"" code))]
                      (swap! traffic conj [:named target])
                      {:success true :result (str "ran-in:" target)})

                    ;; The implicit default connection.
                    (re-find #"hive-mcp-cider-(eval-silent|eval-explicit)" code)
                    (do (swap! traffic conj [:default])
                        {:success true :result "ran-in:default"})

                    :else {:success true :result "\"{}\""}))]
    {:traffic traffic
     :forms forms
     :eval-fn (fn
                ([code] (respond code))
                ([code _ms] (respond code)))}))

(defn- default-traffic
  "The traffic that reached the implicit default connection -- must always be
   empty for a named-session request."
  [traffic]
  (filter #(= :default %) traffic))

;;; =============================================================================
;;; THE INCIDENT: a registered session that is still starting
;;; =============================================================================

(deftest starting-named-session-is-refused-with-a-typed-error
  (testing "the exact incident: session=human-use, registered, status starting"
    (let [{:keys [traffic eval-fn]}
          (starting-harness [{:name "human-use" :status "starting"}])]
      (binding [cider/*eval-fn* eval-fn]
        (doseq [[label params]
                [["handle-eval session" {:code "1" :session "human-use"}]
                 ["handle-eval session_name" {:code "1" :session_name "human-use"}]
                 ["handle-eval name" {:code "1" :name "human-use"}]
                 ["eval-session verb"
                  {:code "1" :session "human-use"}]
                 ["subdomain cider eval"
                  {:command "cider eval" :code "1" :session "human-use"}]]]
          (testing label
            (let [resp (if (= label "eval-session verb")
                         ((get cider/handlers :eval-session) params)
                         (if (= label "subdomain cider eval")
                           (cider/handle-cider-subdomain params)
                           (cider/handle-eval params)))]
              (is (:isError resp)
                  (str label " must refuse a session that is still starting"))
              (is (= :cider/session-starting (:error resp))
                  (str label " must carry the typed refusal, got " (pr-str (:error resp))))
              (is (str/includes? (:text resp) "starting")
                  (str label " must say the session is starting")))))
        (is (empty? (filter #(= :default (first %)) @traffic))
            "ZERO messages may reach the implicit default connection")
        (is (empty? (filter #(= :named (first %)) @traffic))
            "nor may the eval be sent into a session that is not connected")))))

(deftest connecting-named-session-is-refused-too
  (testing "`connecting` is the connect-session in-flight status"
    (let [{:keys [traffic eval-fn]}
          (starting-harness [{:name "crm" :status "connecting"}])]
      (binding [cider/*eval-fn* eval-fn]
        (let [resp (cider/handle-eval {:code "1" :session "crm"})]
          (is (:isError resp))
          (is (= :cider/session-starting (:error resp))))
        (is (empty? (filter #(= :default (first %)) @traffic))
            "never the default connection")))))

(deftest error-and-stale-named-sessions-are-refused
  (doseq [status ["error" "stale"]]
    (testing (str "status " status)
      (let [{:keys [traffic eval-fn]}
            (starting-harness [{:name "dead" :status status}])]
        (binding [cider/*eval-fn* eval-fn]
          (let [resp (cider/handle-eval {:code "1" :session "dead"})]
            (is (:isError resp) (str status " must not silently receive an eval")))
          (is (empty? (filter #(= :default (first %)) @traffic))
              (str status ": never the default connection")))))))

;;; =============================================================================
;;; RETAINED: a connected named session still works
;;; =============================================================================

(deftest connected-named-session-still-routes
  (let [{:keys [traffic eval-fn]}
        (starting-harness [{:name "coord" :status "connected"}
                           {:name "work" :status "connected"}])]
    (binding [cider/*eval-fn* eval-fn]
      (let [resp (cider/handle-eval {:code "(+ 1 2)" :session "work"})]
        (is (not (:isError resp)))
        (is (= "ran-in:work" (:text resp))))
      (is (= [[:named "work"]] (filter #(not= :list (first %)) @traffic))
          "exactly one eval, to the named session")
      (is (empty? (filter #(= :default (first %)) @traffic))))))

(deftest connected-and-starting-coexist-and-the-starting-one-is-refused
  (testing "the incident's shape: another session is happily connected"
    (let [{:keys [traffic eval-fn]}
          (starting-harness [{:name "human-use" :status "starting"}
                             {:name "coord" :status "connected"}])]
      (binding [cider/*eval-fn* eval-fn]
        (let [resp (cider/handle-eval {:code "1" :session "human-use"})]
          (is (:isError resp)
              "a connected sibling must NOT be substituted for the named session")
          (is (= :cider/session-starting (:error resp)))
          (is (str/includes? (:text resp) "human-use")))
        (is (empty? (filter #(= :named (first %)) @traffic))
            "no session received the eval")
        (is (empty? (filter #(= :default (first %)) @traffic))
            "and certainly not the live default connection")))))

;;; =============================================================================
;;; RETAINED: explicitly unnamed behaviour
;;; =============================================================================

(deftest explicitly-unnamed-eval-still-uses-the-default-connection
  (testing "no session param at all keeps the legacy default-connection path"
    (let [{:keys [traffic eval-fn]}
          (starting-harness [{:name "coord" :status "connected"}])]
      (binding [cider/*eval-fn* eval-fn]
        (let [resp (cider/handle-eval {:code "(+ 1 2)"})]
          (is (not (:isError resp)))
          (is (= "ran-in:default" (:text resp)))))
      (is (= 1 (count (filter #(= :default (first %)) @traffic)))
          "an explicitly unnamed eval is still allowed on the default connection"))))

(deftest blank-session-name-is-treated-as-unnamed
  (let [{:keys [traffic eval-fn]}
        (starting-harness [{:name "coord" :status "connected"}])]
    (binding [cider/*eval-fn* eval-fn]
      (let [resp (cider/handle-eval {:code "1" :session "   "})]
        (is (not (:isError resp))))
      (is (= 1 (count (filter #(= :default (first %)) @traffic)))
          "a blank name is not a named request"))))

;;; =============================================================================
;;; The refusal must be a decision, not an eval that happens to fail
;;; =============================================================================

(deftest the-refusal-sends-no-eval-elisp-at-all
  (let [{:keys [forms eval-fn]}
        (starting-harness [{:name "human-use" :status "starting"}])]
    (binding [cider/*eval-fn* eval-fn]
      (cider/handle-eval {:code "(require 'x)" :session "human-use"})
      (is (not-any? #(str/includes? % "hive-mcp-cider-eval-in-session") @forms)
          "the eval is never even attempted in a starting session")
      (is (not-any? #(re-find #"hive-mcp-cider-(eval-silent|eval-explicit)" %) @forms)
          "and the default-connection entry points are never called"))))
