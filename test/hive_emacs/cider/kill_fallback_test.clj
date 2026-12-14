(ns hive-emacs.cider.kill-fallback-test
  "The pid fallback of `cider kill-session` signals only the named session's
   own JVM, and never the operator's Hive MCP nREPL on port 7910. Every process
   boundary is stubbed; no real process is looked up or signalled."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-emacs.cider.kill-fallback :as kf]
            [hive-emacs.tools.cider :as cider]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:private dir "/w/sess/")

(defn- java [pid port & {:keys [cwd] :or {cwd "/w/sess"}}]
  {:pid pid :cwd cwd
   :cmdline ["/usr/bin/java" "-cp" "x" "clojure.main" "-m" "nrepl.cmdline" "--port" (str port)]})

(def ^:private session {:name "s1" :port 7931 :project-dir dir :status "connected"})

(deftest cmdline-port-reads-both-spellings
  (is (= 7931 (kf/cmdline-port ["java" "--port" "7931"])))
  (is (= 7931 (kf/cmdline-port ["java" "--port=7931"])))
  (is (nil? (kf/cmdline-port ["java" "-m" "x"])))
  (is (nil? (kf/cmdline-port ["java" "--port"]))))

(deftest plan-picks-only-the-matching-pid
  (let [procs [(java 100 7931)
               (java 101 7931 :cwd "/other")
               (java 102 7932)
               {:pid 103 :cwd "/w/sess" :cmdline ["bash" "--port" "7931"]}]
        r (kf/plan session procs nil {} 1)]
    (is (result/ok? r))
    (is (= 100 (:pid (:ok r))))))

(deftest plan-refuses-port-7910-explicitly
  (testing "a session naming 7910 is refused before any process is considered"
    (let [r (kf/plan (assoc session :port 7910) [(java 200 7910)] 200 {7910 200} 1)]
      (is (result/err? r))
      (is (= :cider/kill-fallback-protected-port (:error r)))
      (is (str/includes? (:message r) "7910"))))
  (testing "string port 7910 too"
    (is (= :cider/kill-fallback-protected-port
           (:error (kf/plan (assoc session :port "7910") [(java 200 7910)] nil {} 1)))))
  (testing "a candidate that is the 7910 listener is refused even on another port"
    (let [r (kf/plan session [(java 300 7931)] 300 {7910 300} 1)]
      (is (= :cider/kill-fallback-protected-port (:error r))))))

(deftest plan-refuses-ambiguity-mismatch-and-self
  (is (= :cider/kill-fallback-ambiguous
         (:error (kf/plan session [(java 1 7931) (java 2 7931)] nil {} 9))))
  (is (= :cider/kill-fallback-no-process
         (:error (kf/plan session [(java 1 7932)] nil {} 9))))
  (is (= :cider/kill-fallback-listener-mismatch
         (:error (kf/plan session [(java 1 7931)] 55 {} 9))))
  (is (= :cider/kill-fallback-self
         (:error (kf/plan session [(java 9 7931)] nil {} 9))))
  (is (= :cider/kill-fallback-unknown-session (:error (kf/plan nil [] nil {} 9))))
  (is (= :cider/kill-fallback-no-project-dir
         (:error (kf/plan (assoc session :project-dir "") [(java 1 7931)] nil {} 9)))))

(defn- run-kill
  "kill! for SESSIONS-ROW with stubbed boundaries; returns [result signalled]."
  [row procs listeners]
  (let [signalled (atom [])
        removed (atom [])
        r (binding [kf/*session-fn* (fn [n] (when (= n (:name row)) row))
                    kf/*process-table-fn* (constantly procs)
                    kf/*listener-pid-fn* (fn [p] (get listeners p))
                    kf/*self-pid-fn* (constantly 1)
                    kf/*kill-fn* (fn [pid] (swap! signalled conj pid) true)
                    kf/*port-file-fn* (fn [d p] (swap! removed conj [d p]) true)]
            (kf/kill! (:name row)))]
    [r @signalled @removed]))

(deftest kill-signals-exactly-one-pid-and-clears-its-port-file
  (let [[r signalled removed] (run-kill session [(java 100 7931) (java 700 7910 :cwd "/hive-mcp")]
                                        {7931 100 7910 700})]
    (is (result/ok? r))
    (is (= [100] signalled))
    (is (= [[dir 7931]] removed))
    (is (= 100 (get (json/read-str (:ok r)) "pid")))))

(deftest kill-never-signals-7910
  (testing "session registered on 7910"
    (let [[r signalled] (run-kill (assoc session :port 7910 :project-dir "/hive-mcp")
                                  [(java 700 7910 :cwd "/hive-mcp")] {7910 700})]
      (is (result/err? r))
      (is (empty? signalled))))
  (testing "7910's JVM matches a session's cwd and port 7931 argv by accident"
    (let [[r signalled] (run-kill session [(java 700 7931)] {7931 700 7910 700})]
      (is (result/err? r))
      (is (empty? signalled)))))

(deftest kill-refuses-when-nothing-is-proven
  (let [[r signalled] (run-kill session [(java 5 7931 :cwd "/elsewhere")] {})]
    (is (result/err? r))
    (is (empty? signalled)))
  (let [[r signalled] (run-kill nil [] {})]
    (is (= :cider/kill-fallback-unknown-session (:error r)))
    (is (empty? signalled))))

(deftest emacs-unreachable-flags
  (is (kf/emacs-unreachable? {:timed-out true}))
  (is (kf/emacs-unreachable? {:circuit-open true}))
  (is (kf/emacs-unreachable? {:emacs-unresponsive true}))
  (is (not (kf/emacs-unreachable? {:message "unknown session 'ghost'"}))))

;; ── handler wiring ──────────────────────────────────────────────────────────

(deftest handler-falls-back-only-when-emacs-is-unreachable
  (let [kills (atom [])
        fb (fn [n] (swap! kills conj n)
             (result/ok (json/write-str {:killed true :via "pid-fallback"})))]
    (with-redefs [kf/kill! fb]
      (testing "emacsclient timeout -> fallback"
        (binding [cider/*eval-fn* (fn [& _] {:success false :error "timed out" :timed-out true})]
          (let [resp (cider/handle-kill-session {:session_name "s1"})]
            (is (not (:isError resp)))
            (is (= ["s1"] @kills)))))
      (reset! kills [])
      (testing "Emacs answered with a verb error -> no fallback"
        (binding [cider/*eval-fn* (fn [& _] {:success false :error "unknown session 'ghost'"})]
          (let [resp (cider/handle-kill-session {:session_name "ghost"})]
            (is (:isError resp))
            (is (empty? @kills))))))))

(deftest handler-keeps-the-emacs-error-when-the-fallback-refuses
  (with-redefs [kf/kill! (fn [_] (result/err :cider/kill-fallback-protected-port
                                             {:message "port 7910 is protected"}))]
    (binding [cider/*eval-fn* (fn [& _] {:success false :error "timed out" :timed-out true})]
      (let [resp (cider/handle-kill-session {:session_name "s1"})
            text (str (:text resp) (get-in resp [:content 0 :text]))]
        (is (:isError resp))
        (is (str/includes? text "Pid fallback refused"))
        (is (str/includes? text "7910"))))))
