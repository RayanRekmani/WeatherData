(ns weather
  (:require [clojure.pprint :refer [print-table]]
             [clojure.string :as str]))   

(declare main-menu handle-choice)

(defn parse-line
  "Parses a comma-separated line into a weather report map."
  [line]
  (let [[date location temp condition] (str/split line #",")]
    {:date date
     :location location
     :temperature (Integer/parseInt temp)
     :condition condition}))

(defn load-reports
  "Loads weather reports from a file.
  Please refer to https://clojure.org/guides/threading_macros for more details on ->>
  "
  [filename]
  (if (.exists (java.io.File. filename))
    (->> (slurp filename)
         str/split-lines
         (map parse-line)
         vec)
    []))

(defn view-weather-reports 
  [reports]
  (print-table [:date :location :temperature :condition] reports)
  )

(defn filter-weather-reports
  "Write code to filter reports based on condition or temperature range."
  [reports {:keys [condition min-temp max-temp]}] 
  (filter (fn [{:keys [condition :as report-cond] :as report}]
             (and (if condition (= condition (:condition report)) true)
                  (if min-temp (>= (:temperature report) min-temp) true)
                  (if max-temp (<= (:temperature report) max-temp) true)))
           reports))

(defn transform-weather-reports
  "Write code to apply user-selected transformation to the weather report collection."
  [reports]
  (println "Choose a transformation:")
            (println "1. Convert to Fahrenheit")
            (println "2. Convert to Celsius")
            (let [choice (read-line)
                  transformed (case choice
                                "1" (map (fn [r]
                                           (update r :temperature
                                                   (fn [c] (-> c (* 9) (/ 5) (+ 32)))))
                                         reports)
                                "2" (map (fn [r]
                                           (update r :temperature
                                                   (fn [f] (-> f (- 32) (* 5) (/ 9)))))
                                         reports)
                                )]
              (println "Transformed Weather Reports:")
              (vec transformed)))

(defn weather-statistics
  "Write code to prints stats: average, hottest, coldest, unique conditions."
  [reports]
     (let [temps (map :temperature reports)
           avg-temp (/ (reduce + temps) (count temps))
           hottest (apply max-key :temperature reports)
           coldest (apply min-key :temperature reports)
           unique-conditions (->> reports
                                  (map :condition)
                                  set)]
       (println "Weather Statistics")
       (println "---------------------------")
       (println (format "Average temperature: %.2f°C" avg-temp))
       (println (format "Hottest: %s in %s (%d°C, %s)"
                        (:date hottest) (:location hottest) (:temperature hottest) (:condition hottest)))
       (println (format "Coldest: %s in %s (%d°C, %s)"
                        (:date coldest) (:location coldest) (:temperature coldest) (:condition coldest)))
       (println (str "Unique conditions: " (clojure.string/join ", " unique-conditions)))))

(defn exit-program []
  (println "\nThank you for using the Weather Report System. Goodbye!")
  (System/exit 0))

(defn prompt [msg]
  (println msg)
  (read-line))

(defn main-menu
  ([file]
   (main-menu file (load-reports file)))
  ([file reports]
   (println "\n=== Weather Report System ===")
   (println "1. View Weather Reports")
   (println "2. Transform Weather Report")
   (println "3. Filter Weather Reports")
   (println "4. Weather Statistics")
   (println "5. Save and Exit")
   (print "Enter your choice (1-5): ")
   (flush)
   (let [choice (read-line)]
     (handle-choice choice reports file))))

(defn handle-choice [choice reports file]
  (case choice
    "1" (do (view-weather-reports reports)
            (main-menu file reports))
    "2" (let [updated (transform-weather-reports reports)]
          (main-menu file updated))
    "3" (do 
          (println "Filter by:")
          (println "1. Condition")
          (println "2. Temperature range")
          (let [option (read-line)
                filters (case option
                          "1" (let [cond (prompt "Enter condition (e.g., Sunny, Rain, etc.):")]
                                {:condition cond})
                          "2" (let [min (prompt "Enter minimum temperature:")
                                    max (prompt "Enter maximum temperature:")]
                                {:min-temp (Integer/parseInt min)
                                 :max-temp (Integer/parseInt max)}))]
            (let [filtered (filter-weather-reports reports filters)]
              (view-weather-reports filtered))
            (main-menu file reports)))
    "4" (do (weather-statistics reports) 
            (main-menu file reports))
    "5" (exit-program)
    (do (println "Invalid option. Try again.")
        (main-menu file reports))))

;; Entry point
(defn -main [& args]
  (let [file "weather_data.txt"]
    (main-menu file)))

(-main)