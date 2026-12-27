(ns geschichte.native-cli
  "The `ges` of the native image: what `geschichte.code.available` would load when
  it is asked for has to be in the image."
  (:gen-class)
  (:require [geschichte.cli :as cli]
            [geschichte.code.lesart]
            [geschichte.code.python]
            [lesart.markdown]))

(defn -main [& arguments]
  (apply cli/-main arguments))
