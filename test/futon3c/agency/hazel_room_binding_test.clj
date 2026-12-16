(ns futon3c.agency.hazel-room-binding-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.agency.hazel-room-binding :as binding]))

(def pattern-monkey-edge
  {"hx/props"
   {"excursion/source-endpoint" "futon3c-d/excursion/pattern-monkey"
    "hazel-room/target-endpoint" "hazel/room/pattern-monkey"
    "hazel-room/path" "/rooms/pattern-monkey/room.hz"}})

(deftest explicit-substrate-relation-becomes-a-clock-binding
  (is (= {"pattern-monkey"
          {:path "/rooms/pattern-monkey/room.hz"
           :room-endpoint "hazel/room/pattern-monkey"
           :futon-address nil
           :address-source nil
           :excursion-endpoint "futon3c-d/excursion/pattern-monkey"
           :source :substrate-2}}
         (binding/binding-index [pattern-monkey-edge]))))

(deftest ambiguous-excursion-id-refuses-to-choose-a-room
  (testing "a clock without repository identity cannot silently pick one duplicate"
    (let [other (assoc-in pattern-monkey-edge ["hx/props" "hazel-room/path"]
                          "/other/pattern-monkey/room.hz")]
      (is (empty? (binding/binding-index [pattern-monkey-edge other]))))))

(deftest excursion-metadata-cannot-mint-a-futon-address
  (let [invented (assoc-in pattern-monkey-edge
                           ["hx/props" "hazel-room/futon-address"] "F 3.20")]
    (is (nil? (get-in (binding/binding-index [invented])
                      ["pattern-monkey" :futon-address])))))

(deftest direct-hazel-clock-remains-authoritative
  (is (= {:path "/rooms/direct/room.hz" :source :direct-hazel-clock}
         (binding/room-for-clock {:hazel-room-id "/rooms/direct/room.hz"}))))
