(ns hive-emacs.cider.eval-port
  "Which nREPL a CIDER eval names, and how the session registry answers for it.

   Pure except for the port-file boundary `*port-file-fn*` and the registry
   boundary `*sessions-fn*`. The eval handler in hive-emacs.tools.cider routes
   on `resolve-port`: a named port is connected to and never spawned beside,
   so a worktree that already runs an nREPL never gets a second JVM; a port
   file naming another project's live session is refused."
  (:require [clojure.string :as str]
            [hive-dsl.result :as result]
            [hive-emacs.cider.spawn :as spawn]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:dynamic *port-file-fn*
  "Port-file boundary: (f directory) -> the text of DIRECTORY's .nrepl-port,
   or nil when it has none. Tests bind a stub."
  (fn [directory]
    (let [f (java.io.File. (str directory) ".nrepl-port")]
      (when (.isFile f)
        (slurp f)))))

(def order
  "Where eval looks for its nREPL, in order. Every port error names it."
  (str "1. the port param, 2. <directory>/.nrepl-port, "
       "3. the directory's auto-<hash> session, spawned when none is connected"))

(defn parse-port
  "V as a TCP port number, or nil when it is not one."
  [v]
  (let [n (cond (integer? v) (long v)
                (string? v)  (parse-long (str/trim v))
                :else        nil)]
    (when (and n (< 0 n 65536)) n)))

(def ^:dynamic *sessions-fn*
  "Session-registry boundary: (f) -> session rows {:name :port :status
   :project-dir}, as the Emacs half publishes them in cider-spawns.json. Read
   from disk, never over emacsclient. Tests bind a stub."
  (fn [] (vals (spawn/read-registry))))

(def live-statuses
  "Registry statuses of a session that serves, or is about to serve, its port."
  #{"starting" "connecting" "connected"})

(defn canonical-dir
  "DIR with symlinks resolved and no trailing slash, or nil when blank."
  [dir]
  (when-not (str/blank? (str dir))
    (let [f (java.io.File. (str dir))]
      (or (result/rescue nil (.getCanonicalPath f))
          (str/replace (.getAbsolutePath f) #"/+$" "")))))

(defn port-owners
  "Live SESSIONS on PORT that name a project-dir."
  [sessions port]
  (filter (fn [s]
            (and (contains? live-statuses (:status s))
                 (= port (parse-port (:port s)))
                 (not (str/blank? (str (:project-dir s))))))
          sessions))

(defn foreign-owner-err
  "An err when the live sessions on NAMED's port all belong to project-dirs
   other than DIRECTORY; nil when one of them is DIRECTORY's or none names a
   project-dir."
  [{:keys [port source]} directory]
  (let [owners (port-owners (result/rescue nil (*sessions-fn*)) port)
        mine   (canonical-dir directory)]
    (when (and (seq owners)
               (not-any? #(= mine (canonical-dir (:project-dir %))) owners))
      (let [s (first owners)]
        (result/err :cider/port-foreign-project
                    {:message (str "port " port " (taken from " source ") is served by session "
                                   (:name s) " whose project-dir is " (:project-dir s)
                                   ", not the caller's directory " directory
                                   ". Nothing was evaluated. Spawn this directory's own nREPL, "
                                   "remove the stale " source ", or pass port. Resolution order: "
                                   order)})))))

(defn resolve-port
  "The nREPL an eval names, as a Result: (ok {:port n :source s}) from the
   port param (its :port_source says where the caller got it) or from
   DIRECTORY's .nrepl-port; (ok nil) when neither names one; an err when one
   is named but is not a port, or when the .nrepl-port names a port a live
   session of another project-dir serves (`foreign-owner-err`)."
  [params directory]
  (let [given (:port params)
        bad   (fn [what]
                (result/err :cider/bad-port
                            {:message (str what ", not a TCP port (1-65535). Resolution order: "
                                           order)}))]
    (cond
      (some? given)
      (if-let [n (parse-port given)]
        (result/ok {:port n :source (or (not-empty (str (:port_source params))) "the port param")})
        (bad (str "the port param is " (pr-str given))))

      (str/blank? directory)
      (result/ok nil)

      :else
      (let [file (.getPath (java.io.File. (str directory) ".nrepl-port"))
            text (result/rescue nil (*port-file-fn* directory))]
        (cond
          (nil? text)       (result/ok nil)
          (parse-port text) (let [named {:port (parse-port text) :source file}]
                              (or (foreign-owner-err named directory)
                                  (result/ok named)))
          :else             (bad (str file " holds " (pr-str (str/trim text)))))))))

(defn session-on-port
  "Name of a connected session whose nREPL listens on PORT, or nil."
  [sessions port]
  (some (fn [s]
          (when (and (= "connected" (:status s))
                     (= port (parse-port (:port s))))
            (:name s)))
        sessions))

(defn session-state
  "How the registry describes session NAME, for an error message."
  [sessions name]
  (if-let [s (first (filter #(= name (:name %)) sessions))]
    (str (:status s) (when-let [why (not-empty (str (:reason s)))] (str " (" why ")")))
    "not registered"))

(defn unreachable
  "The err for PORT, taken from SOURCE, that did not give a connected session."
  [{:keys [port source]} why]
  (result/err :cider/port-unreachable
              {:message (str "no nREPL answered on port " port " (taken from " source
                             "): " why ". Nothing was spawned. Start that nREPL, correct "
                             source ", or pass port. Resolution order: " order)}))
