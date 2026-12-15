(ns campaign5.languages
  (:require
    [campaign5.util :as u]
    [clojure.string :as str]
    [sns.sdk.protocols :as p]))

(def ^:private earth-radius-km 6371.0)

(def ^:private max-distance-km
  "Half the earth's circumference: the furthest two places can be."
  (* Math/PI earth-radius-km))

(defn- genetic-closeness
  "Share of the longer lineage that the two languages have in common, as URIEL measures it."
  [{a :lineage} {b :lineage}]
  (let [shared (count (take-while true? (map = a b)))]
    (/ (* 100.0 shared) (max (count a) (count b)))))

(defn- distance-km
  "Great-circle distance, by the haversine formula."
  [{lat1 :lat lon1 :lon} {lat2 :lat lon2 :lon}]
  (let [half-chord (fn [from to] (Math/pow (Math/sin (/ (Math/toRadians (- to from)) 2)) 2))
        h (+ (half-chord lat1 lat2)
             (* (Math/cos (Math/toRadians lat1))
                (Math/cos (Math/toRadians lat2))
                (half-chord lon1 lon2)))]
    (* 2 earth-radius-km (Math/asin (Math/sqrt (min 1.0 h))))))

(defn- comparison [x y]
  (let [genetic (genetic-closeness x y)
        km (distance-km x y)
        geographic (* 100 (- 1 (/ km max-distance-km)))]
    {:genetic    (Math/round ^double genetic)
     :geographic (Math/round ^double geographic)
     :km         (Math/round ^double km)
     :overall    (Math/round ^double (/ (+ genetic geographic) 2))}))

(defn- guess-item [rank [guess {:keys [overall genetic geographic km]}]]
  {:item/title    (str "#" rank " " guess)
   :item/body     (str overall "% close")
   :item/metadata [(str "Genetic: " genetic "%")
                   (format "Geographic: %s%% (%,d km)" geographic km)]})

(defn- ranked
  "Competition ranking (1, 2, 2, 4) by overall closeness."
  [results]
  (let [sorted (sort-by (comp - :overall second) results)]
    (map (fn [[_ {:keys [overall]} :as result] earlier]
           [(inc (count (take-while #(not= overall (:overall (second %))) earlier))) result])
         sorted
         (reductions conj [] sorted))))

(defn- check-languages! [languages langs]
  (when-let [unknown (seq (distinct (remove languages langs)))]
    (throw (ex-info (str "Unknown language: " (str/join ", " unknown))
                    {:view-model {:loot/title    (str "Unknown language: " (str/join ", " unknown))
                                  :loot/subtitle "Pick from the suggested options"
                                  :loot/error?   true}}))))

(defrecord LanguageDistances [languages]
  p/Generator
  (loot-spec [_]
    (let [options (sort (keys languages))]
      {:generate-label "Compare"
       :inputs         [{:id :main :label "Language" :type :enum :options options}
                        {:id :guesses :label "Guess" :type :enum :options options :list? true}]}))
  (generate [_ {{:keys [main guesses]} :inputs}]
    (let [guesses (into [] (comp (map str/trim) (remove str/blank?) (distinct)) guesses)]
      (check-languages! languages (cons main guesses))
      {:loot/title    (str "Closest to " main)
       :loot/sections [{:section/items (if (seq guesses)
                                         (mapv (fn [[rank result]] (guess-item rank result))
                                               (ranked (map (juxt identity #(comparison (languages main) (languages %)))
                                                            guesses)))
                                         [{:item/body "No guesses entered."}])}]})))

(defn -language-distance-generator [_]
  (->> (u/read-edn-resource "data/glottolog.edn")
       (into {} (map (juxt :name identity)))
       ->LanguageDistances))

(comment
  (-> (-language-distance-generator {})
      (p/generate {:inputs {:main    "Spanish"
                            :guesses ["Portuguese" "Italian" "Japanese" "Basque" "Catalan"]}})))
