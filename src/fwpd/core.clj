(ns fwpd.core 
  (:require
    [clojure.string :as str]))

(def filename "suspects.csv")

(def vamp-keys [:name :glitter-index])

(defn str->int
  [str]
  (Integer. str))

(def conversions {:name identity
                  :glitter-index str->int})

(def validation-fns {:name string?
                     :glitter-index integer?})

(defn parse
  "Convert a CSV into rows of columns"
  [string]
  (map #(str/split % #",")
       (str/split string #"\n")))

(defn convert
  [vamp-key value]
  ((conversions vamp-key) value))

(defn mapify
  "Return a seq of maps like {:name \"Edward Cullen\" :glitter-index 10}"
  [rows]
  (map (fn [unmapped-row]
         (reduce (fn [row-map [vamp-key value]]
                   (assoc row-map vamp-key (convert vamp-key value)))
                 {}
                 (map vector vamp-keys unmapped-row))) 
       rows))

(defn glitter-filter
  [minimum-glitter records] 
   (map 
    #(:name %) 
    (filter #(>= (:glitter-index %) minimum-glitter) records)))

(defn validate
  "Validate a suspect structure in form {:name \"Edward Cullen\" :glitter-index 10}"
  [fns record]
  (and (= 2 (count record)) (reduce (fn [acc curr]
            (and acc ((first curr) record)))
          true 
          fns)))

(defn append 
  "Append a new suspect in list"
  [sus-list new-suspect]
  (if (validate validation-fns new-suspect)
    (conj sus-list (:name new-suspect))
    sus-list))

(defn csv-stringfy
  "Convert a seq of suspects to a CSV string"
  [sus-list]
  (reduce (fn [acc suspect-prop]
            (str acc (str/join "," (vals suspect-prop)) "\n"))
          ""
          sus-list))

(defn -main [& _]
  (->> filename
       slurp
       parse
       mapify
       (glitter-filter 3)))
