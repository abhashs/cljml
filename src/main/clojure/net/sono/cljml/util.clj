(ns net.sono.cljml.util)

(defn make-proxy-form [base-class args overrides]
  `(proxy [~base-class] ~args
     ~@(for [[method-name method-impl] overrides]
         `(~method-name [~'& ~'args]
            (apply ~method-impl ~'this ~'args)))))

(defn to-ref-atom [name]
  (symbol (str name "*")))

(defonce socket-repl-server (atom nil))

(defn start-repl! []
  (when-not @socket-repl-server
    (try
      (require 'clojure.core.server)
      (reset! socket-repl-server
              ((resolve 'clojure.core.server/start-server)
               {:name          "tapped-repl"
                :port          5555
                :accept        'clojure.core.server/repl
                :server-daemon false}))
      (println "Socket REPL server started on port 5555")
      (catch Exception e
        (println "Failed to start Socket REPL:" (.getMessage e))))))