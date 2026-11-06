(ns hive-emacs.claude-terminal-test
  "The :claude terminal over a stub evaluator: no Emacs, no host."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.terminal :as term]
            [hive-emacs.bridge-loader :as loader]
            [hive-emacs.claude-terminal :as ct]))

;; SPDX-License-Identifier: MIT

(use-fixtures :each
  (fn [t] (loader/invalidate-ready!) (ct/reset-load-state!) (t)))

(defn- emacs
  "Evaluator double. `answers` maps a substring of the code to the result
   map; anything else succeeds with \"t\". Every code string lands in `seen`."
  [seen answers]
  (fn [code _timeout]
    (swap! seen conj code)
    (or (some (fn [[k v]] (when (str/includes? code k) v)) answers)
        {:success true :result "t"})))

(def ^:private live {"emacs-pid" {:success true :result "\"42|1.0\""}})

(deftest the-id-is-unchanged-so-live-lings-keep-resolving
  (is (= :claude (term/terminal-id (ct/make-claude-terminal (emacs (atom []) live))))))

(deftest spawn-elisp-quotes-everything-the-agent-supplies
  (let [code (ct/spawn-elisp "ling-1" "x\" (shell-command \"rm\")" ["a" "b"] "/w d" nil)]
    (is (str/starts-with? code "(json-encode (hive-claude-bridge-api-spawn \"ling-1\" "))
    (is (str/includes? code "\"x\\\" (shell-command \\\"rm\\\")\"") "the name stays one string literal")
    (is (str/includes? code "'(\"a\" \"b\")"))
    (is (str/includes? code "\"/w d\" 1 nil nil))"))))

(deftest status-merges-the-bridge-answer
  (let [t (ct/make-claude-terminal
           (emacs (atom []) (assoc live "bridge-api-status"
                                   {:success true :result "{\"buffer-alive\":true,\"status\":\"idle\"}"})))]
    (is (= {:x 1 :slave/id "l" :elisp-alive? true :terminal-status "idle"}
           (term/terminal-status t {:id "l"} {:x 1})))))

(deftest a-short-task-is-sent-as-typed-text
  (let [task (apply str (repeat ct/max-inline-task-chars "a"))]
    (is (= task (ct/deliverable-task "l" task (fn [_ _] (throw (ex-info "must not write" {}))))))))

(deftest a-long-task-goes-whole-through-a-file
  (let [task    (str (apply str (repeat 3500 "b")) " END")
        written (atom nil)
        sent    (ct/deliverable-task "l" task (fn [id t] (reset! written [id t]) "/tmp/brief.md"))]
    (is (= ["l" task] @written) "the file gets every character")
    (is (str/includes? sent "/tmp/brief.md"))
    (is (< (count sent) ct/max-inline-task-chars))
    (testing "a long task that cannot be written fails the dispatch"
      (is (thrown? clojure.lang.ExceptionInfo (ct/deliverable-task "l" task (fn [_ _] nil)))))))

(deftest dispatch-of-a-long-task-sends-the-pointer-not-the-text
  (let [seen (atom [])
        t    (ct/make-claude-terminal
              (emacs seen (assoc live "bridge-api-dispatch" {:success true :result "{\"sent\":true}"})))
        task (str "/w/funeraria-wt/po " (apply str (repeat 3500 "c")))]
    (is (true? (term/terminal-dispatch! t {:id "pa30"} {:task task})))
    (let [code (some #(when (str/includes? % "bridge-api-dispatch") %) @seen)
          path (second (re-find #"in the file (\S+) " code))]
      (is (not (str/includes? code task)))
      (is (= task (slurp path)) "the file holds the whole task")
      (.delete (java.io.File. ^String path)))))

(deftest kill-reports-each-outcome
  (doseq [[why answer expected] [["killed"  {:success true :result "{\"killed\":true}"}  {:killed? true :id "l"}]
                                 ["blocked" {:success true :result "{\"killed\":false}"} {:killed? false :id "l" :reason :kill-blocked}]
                                 ["error"   {:success false :error "down"}              {:killed? false :id "l" :reason :elisp-error :error "down"}]]]
    (testing why
      (is (= expected (term/terminal-kill! (ct/make-claude-terminal (emacs (atom []) (assoc live "bridge-api-kill" answer)))
                                           {:id "l"}))))))

(deftest a-failed-spawn-throws
  (let [t (ct/make-claude-terminal (emacs (atom []) (assoc live "bridge-api-spawn" {:success false :error "no"})))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spawn failed" (term/terminal-spawn! t {:id "l"} {})))))

(deftest a-spawn-succeeds-only-once-the-ling-buffer-is-live
  (binding [ct/*start-poll* {:attempts 3 :sleep-ms 0}]
    (testing "the buffer appears on the second status read"
      (let [reads (atom 0)
            ev    (fn [code _]
                    (cond
                      (clojure.string/includes? code "emacs-pid") {:success true :result "\"42|1.0\""}
                      (clojure.string/includes? code "bridge-api-status")
                      {:success true :result (if (< (swap! reads inc) 2)
                                               "{\"buffer-alive\":false}"
                                               "{\"buffer-alive\":true}")}
                      :else {:success true :result "t"}))]
        (is (= "l" (term/terminal-spawn! (ct/make-claude-terminal ev) {:id "l"} {})))))
    (testing "Emacs accepts the spawn but no buffer ever appears"
      (let [t (ct/make-claude-terminal
               (emacs (atom []) (assoc live "bridge-api-status" {:success true :result "{\"buffer-alive\":false}"})))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no live Claude buffer appeared"
                              (term/terminal-spawn! t {:id "l"} {})))))))

(deftest dispatch-reads-the-bridge-verdict-not-just-the-eval
  (testing "the bridge sent the prompt"
    (let [t (ct/make-claude-terminal
             (emacs (atom []) (assoc live "bridge-api-dispatch"
                                     {:success true :result "{\"sent\":true,\"slave-id\":\"l\"}"})))]
      (is (true? (term/terminal-dispatch! t {:id "l"} {:task "do it"})))))
  (testing "no live buffer: the bridge answers null, and that is a failed dispatch"
    (let [t (ct/make-claude-terminal
             (emacs (atom []) (assoc live "bridge-api-dispatch" {:success true :result "null"})))
          e (try (term/terminal-dispatch! t {:id "l"} {:task "do it"}) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (re-find #"no live Claude buffer" (str (ex-message e))))
      (is (= :error (:slave-status (ex-data e))))))
  (testing "an eval failure still throws"
    (let [t (ct/make-claude-terminal
             (emacs (atom []) (assoc live "bridge-api-dispatch" {:success false :error "down"})))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"dispatch failed"
                            (term/terminal-dispatch! t {:id "l"} {:task "x"}))))))

(deftest features-load-once-per-emacs-session
  (let [seen (atom [])
        fp   (atom "\"42|1.0\"")
        f    (emacs seen {"emacs-pid"   {:success true :result "\"42|1.0\""}
                          "(featurep 'hive-claude-bridge)" {:success true :result "\"t\""}})
        eval (fn [code t] (if (str/includes? code "emacs-pid") {:success true :result @fp} (f code t)))
        loads #(count (filter (fn [c] (str/includes? c "(require 'hive-claude-config)")) @seen))]
    (is (true? (ct/ensure-loaded! eval)))
    (is (true? (ct/ensure-loaded! eval)))
    (is (= 1 (loads)) "same session: loaded once")
    (reset! fp "\"43|2.0\"")
    (is (true? (ct/ensure-loaded! eval)))
    (is (= 2 (loads)) "a restarted Emacs gets the features again")))

(deftest registration-goes-through-the-host-terminal-ports
  (testing "no :terminal/register! port: a quiet no"
    (is (false? (ct/register! {} (emacs (atom []) live))))
    (is (nil? (ct/unregister! {} (emacs (atom []) live)))))
  (testing "the ports receive the :claude terminal and its removal"
    (let [calls (atom [])
          ports {:terminal/register!    (fn [id t] (swap! calls conj [:register id (term/terminal-id t)]) {:registered? true})
                 :terminal/deregister!  (fn [id] (swap! calls conj [:deregister id]))
                 :catchup/spawn-context (constantly "ctx")}]
      (is (true? (ct/register! ports (emacs (atom []) live))))
      (ct/unregister! ports (emacs (atom []) live))
      (is (= [[:register :claude :claude] [:deregister :claude]] @calls)))))
