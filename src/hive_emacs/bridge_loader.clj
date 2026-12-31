(ns hive-emacs.bridge-loader
  "Loader for the Emacs-side hive-mcp bridge."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

(def ^:private addons-marker "hive-mcp-addons.el")

(def ^:private runtime-marker "clojure-elisp/clojure-elisp-runtime.el")

(defn- jar-cache-dir
  "Cache directory for .el files extracted from JAR — keyed by jar name+mtime."
  ^java.io.File [^java.util.jar.JarFile jar]
  (let [f (io/file (.getName jar))]
    (io/file (System/getProperty "user.home")
             ".cache" "hive-emacs" "bridge"
             (str (.getName f) "-" (.lastModified f)))))

(defn- extract-jar-elisp!
  "Extract the sibling .el entries of URL's jar entry into the per-jar cache.
   Returns the cache directory's absolute path, or nil when nothing extracted."
  [^java.net.URL url]
  (let [conn ^java.net.JarURLConnection (.openConnection url)
        jar (.getJarFile conn)
        entry (.getEntryName conn)
        slash (.lastIndexOf entry "/")
        prefix (if (neg? slash) "" (subs entry 0 (inc slash)))
        cache (jar-cache-dir jar)]
    (doseq [^java.util.jar.JarEntry e (enumeration-seq (.entries jar))
            :let [n (.getName e)
                  rel (when (and (str/starts-with? n prefix)
                                 (str/ends-with? n ".el"))
                        (subs n (count prefix)))]
            :when (and rel (seq rel) (not (str/includes? rel "/")))]
      (let [out (io/file cache rel)]
        (when-not (.exists out)
          (io/make-parents out)
          (with-open [in (.getInputStream jar e)]
            (io/copy in out)))))
    (when (.exists cache) (.getAbsolutePath cache))))

(defn- resource->load-dir
  "Directory Emacs can add to load-path for a classpath resource URL.
   file: URLs resolve to the containing directory; jar: URLs extract their
   sibling .el entries into a per-jar cache directory."
  [^java.net.URL url]
  (case (.getProtocol url)
    "file" (.getParent (io/file (.getPath url)))
    "jar" (extract-jar-elisp! url)
    nil))

(def ^:private load-lock
  (Object.))

(defn resolve-elisp-dirs
  "Return bridge and runtime load-path directories found on the classpath.
   RESOURCE-FN maps a resource path to a URL; defaults to `io/resource`."
  ([] (resolve-elisp-dirs io/resource))
  ([resource-fn]
   (into []
         (keep #(some-> (resource-fn %) resource->load-dir))
         [addons-marker runtime-marker])))

(defn load-path-elisp
  "Build Elisp that adds directories to load-path."
  [dirs]
  (format "(progn %s t)"
          (str/join " "
                    (map #(format "(add-to-list 'load-path %s)" (pr-str %))
                         dirs))))

(def ^:private ready-condition
  "Elisp condition: the loaded bridge exposes its required API."
  (str "(and "
       "(featurep 'hive-mcp) "
       "(featurep 'hive-mcp-cider) "
       "(fboundp 'hive-mcp-mode) "
       "(fboundp 'hive-mcp-cider-spawn-session) "
       "(fboundp 'hive-mcp-cider-eval-in-session) "
       "(fboundp 'hive-mcp-cider-list-sessions) "
       "(bound-and-true-p hive-mcp-mode))"))

(defn bridge-ready-elisp
  "Build Elisp that fails unless the loaded bridge exposes its required API."
  []
  (str "(progn "
       "(unless " ready-condition " "
       "(error \"hive-emacs bridge entrypoints unavailable\")) "
       "t)"))

(defn load-entrypoints-elisp
  "Build Elisp that requires and validates the bridge entrypoints."
  []
  (str "(progn "
       "(require 'hive-mcp) "
       "(require 'hive-mcp-cider) "
       "(unless (and "
       "(fboundp 'hive-mcp-mode) "
       "(fboundp 'hive-mcp-cider-spawn-session) "
       "(fboundp 'hive-mcp-cider-eval-in-session) "
       "(fboundp 'hive-mcp-cider-list-sessions)) "
       "(error \"hive-emacs bridge entrypoints unavailable\")) "
       "(hive-mcp-mode 1) "
       "(unless (bound-and-true-p hive-mcp-mode) "
       "(error \"hive-mcp-mode failed to enable\")) "
       "t)"))

(defn- eval-success?
  [result]
  (true? (:success result)))

(defn ensure-loaded!
  "Ensure required bridge entrypoints are ready in Emacs.

   Injects any classpath-resolved elisp dirs into load-path, then requires the
   entrypoints. An empty dir set is NOT fatal: Emacs may already carry the
   bridge on its own load-path, so the require is attempted regardless.

   EVAL-FN accepts Elisp plus timeout milliseconds and returns a map with
   :success."
  [eval-fn]
  (locking load-lock
    (if (eval-success? (eval-fn (bridge-ready-elisp) 5000))
      true
      (let [dirs (resolve-elisp-dirs)]
        (boolean
         (and (or (empty? dirs)
                  (eval-success? (eval-fn (load-path-elisp dirs) 5000)))
              (eval-success? (eval-fn (load-entrypoints-elisp) 15000))))))))

(def ^:private ready-latch
  "True once `ensure-loaded-once!` has observed a successful load."
  (atom false))

(defn invalidate-ready!
  "Clear the ready latch. The next `ensure-loaded-once!` re-runs the load."
  []
  (reset! ready-latch false)
  nil)

(defn ensure-loaded-once!
  "`ensure-loaded!` behind a success latch: the elisp round-trip is paid once
   per process. A failed attempt is NOT latched — a later call retries."
  [eval-fn]
  (or @ready-latch
      (let [loaded? (ensure-loaded! eval-fn)]
        (when loaded? (reset! ready-latch true))
        loaded?)))

(def bridge-unavailable-hint
  "What to do when the bridge entrypoints do not load. Callers that only print
   :error (the git/magit tool does) must still tell the user how to recover."
  (str "Fix: check the Emacs daemon answers (emacsclient --eval t), then that "
       "hive-mcp.el is on its load-path ((locate-library \"hive-mcp\")) and "
       "(require 'hive-mcp) succeeds. Plain CLI git works meanwhile."))

(defn bridge-unavailable
  "The failure map `eval-with-bridge` answers when the bridge cannot load.
   :error starts with the stable message and carries the fix hint, so a
   caller that surfaces only :error still shows it; :hint repeats it alone."
  []
  {:success false
   :error (str "Emacs bridge entrypoints failed to load. " bridge-unavailable-hint)
   :hint bridge-unavailable-hint
   :bridge-unavailable true})

(def bridge-absent-marker
  "Text of the error `checked-elisp` signals when the bridge is not loaded."
  "hive-emacs bridge absent, code not evaluated")

(defn checked-elisp
  "Elisp that evaluates CODE when the bridge is ready, else signals
   `bridge-absent-marker` without evaluating it. CODE ends on its own line, so
   a trailing `;` comment cannot swallow the closing paren. Pure."
  [code]
  (str "(progn (unless " ready-condition
       " (error " (pr-str bridge-absent-marker) ")) "
       code "\n)"))

(m/=> checked-elisp [:=> [:cat :string] :string])

(defn- bridge-absent?
  "True when RESPONSE is the refusal `checked-elisp` signals. Pure."
  [{:keys [success error]}]
  (and (not success) (str/includes? (str error) bridge-absent-marker)))

(m/=> bridge-absent? [:=> [:cat [:maybe :map]] :boolean])

(defn eval-with-bridge
  "Evaluate CODE with TIMEOUT-MS in one evaluation that first checks the bridge
   entrypoints. When they are missing CODE has not run: the bridge is loaded
   and CODE evaluated after it. Returns the evaluator result map, or
   `bridge-unavailable` when the bridge cannot load."
  [eval-fn code timeout-ms]
  (let [response (eval-fn (checked-elisp code) timeout-ms)]
    (cond
      (not (bridge-absent? response)) response
      (ensure-loaded! eval-fn)        (eval-fn code timeout-ms)
      :else                           (bridge-unavailable))))
