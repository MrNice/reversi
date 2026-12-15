(ns reversi.dom
  "Stand-in for reagent 0.5 (2015). Renders hiccup straight to the DOM and
   re-renders the whole tree on the next animation frame whenever a watched
   atom changes. An 8 x 8 board is small enough that diffing isn't needed."
  (:require [clojure.string :as str]
            [cljs.reader]))

(defn- parse-tag [tag]
  (let [[_ el id classes] (re-matches #"([^#.]+)(?:#([^.]+))?(?:\.(.+))?" (name tag))]
    [el id (when classes (str/replace classes "." " "))]))

(declare build)

(defn- append! [parent child]
  (cond
    (nil? child) nil
    (or (seq? child) (list? child)) (doseq [c child] (append! parent c))
    (vector? child) (.appendChild parent (build child))
    :else (.appendChild parent (.createTextNode js/document (str child)))))

(defn- set-attrs! [el attrs]
  (doseq [[k v] attrs]
    (case k
      :style (doseq [[sk sv] v] (.setProperty (.-style el) (name sk) sv))
      :on-click (.addEventListener el "click" v)
      :class (when (and (string? v) (seq v)) (.add (.-classList el) v))
      (.setAttribute el (name k) v))))

(defn build [[head & body]]
  (if (fn? head)
    (build (apply head body))
    (let [[tag id classes] (parse-tag head)
          el (.createElement js/document tag)
          [attrs children] (if (map? (first body)) [(first body) (rest body)] [nil body])]
      (when id (set! (.-id el) id))
      (when classes (set! (.-className el) classes))
      (set-attrs! el attrs)
      (doseq [c children] (append! el c))
      el)))

(defn mount! [component node & atoms]
  (let [queued (volatile! false)
        draw (fn []
               (vreset! queued false)
               (.replaceChildren node (build [component])))
        schedule (fn [& _]
                   (when-not @queued
                     (vreset! queued true)
                     (js/requestAnimationFrame draw)))]
    (doseq [a atoms] (add-watch a ::render schedule))
    (draw)))

(defn persisted
  "Stand-in for alandipert/storage-atom: an atom kept in localStorage."
  [init k]
  (let [key (str "reversi:" (name k))
        saved (try (some-> (.getItem js/localStorage key) cljs.reader/read-string)
                   (catch :default _ nil))
        a (atom (if (some? saved) saved init))]
    (add-watch a ::persist
               (fn [_ _ _ v]
                 (try (.setItem js/localStorage key (pr-str v)) (catch :default _ nil))))
    a))
