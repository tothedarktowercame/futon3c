(ns futon3c.wm.runner-service-paths-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon3c.wm.runner-service :as service]))

(deftest configured-paths-follow-code-root-or-user-home
  (let [explicit (service/configured-paths nil "/srv/futon" "/ignored")
        unset (service/configured-paths nil nil "/users/rob")
        blank (service/configured-paths nil "" "/users/rob")
        zone-old (service/configured-paths nil "/home/joe/code" "/ignored")
        zone-new (service/configured-paths nil nil "/home/joe")]
    (is (= "/srv/futon/futon2" (:futon2-repo explicit)))
    (is (= "/users/rob/code/futon2" (:futon2-repo unset)))
    (is (= unset blank))
    (is (= "/users/rob/code/storage/operator-turns/mined-pattern-graph.json"
           (str (io/file (-> unset :futon2-repo io/file .getParent)
                         "storage" "operator-turns" "mined-pattern-graph.json"))))
    (is (= zone-old zone-new))))
