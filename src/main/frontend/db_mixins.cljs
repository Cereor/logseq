(ns frontend.db-mixins
  "Rum mixins that depend on db"
  (:require [datascript.core :as d]
            [frontend.db.conn :as conn]
            [frontend.db.react :as react]
            [rum.core :as rum]))

(def query
  {:init
   (fn [state]
     (assoc state :reactive-queries (atom #{})))
   :wrap-render
   (fn [render-fn]
     (fn [state]
       (binding [react/*query-component* (:rum/react-component state)
                 react/*reactive-queries* (:reactive-queries state)]
         (render-fn state))))
   :will-unmount
   (fn [state]
     (react/remove-query-component! (:rum/react-component state))
     state)})

(defn graph-query
  "Keep the result of `(query-fn db)` in the component state under `k`, as an
  atom, and refresh it after every change to the graph.

  Unlike `react/q` this has no time limit: that one stops refreshing any query
  slower than 80ms, which whole-graph queries are on a phone. The component's
  first argument has to be the repo; key the component by it."
  [k query-fn]
  (let [listener-key #(keyword "graph-query" (str (hash k) "-" (:rum/id %)))]
    {:will-mount
     (fn [state]
       (let [repo (first (:rum/args state))
             run #(when-let [db (conn/get-db repo)] (query-fn db))]
         (assoc state
                k (atom (run))
                ::run run
                ::timer (atom nil))))
     :did-mount
     (fn [state]
       (let [comp (:rum/react-component state)
             {::keys [run timer]} state
             refresh! (fn []
                        (reset! (get state k) (run))
                        (rum/request-render comp))]
         (when-let [conn (conn/get-db (first (:rum/args state)) false)]
           (d/listen! conn (listener-key state)
                      (fn [tx-report]
                        (when (seq (:tx-data tx-report))
                          (js/clearTimeout @timer)
                          (reset! timer (js/setTimeout refresh! 60)))))))
       state)
     :will-unmount
     (fn [state]
       (js/clearTimeout @(::timer state))
       (when-let [conn (conn/get-db (first (:rum/args state)) false)]
         (d/unlisten! conn (listener-key state)))
       state)}))
