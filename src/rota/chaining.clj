(ns rota.chaining)

(def rules
  "Three rules about Bosco. Each rule has one or more conditions and
  exactly one conclusion."
  [ ;; 1. IF Bosco is a head chef THEN Bosco can cook.
   {:name :chef-can-cook
    :conditions #{[:has-skill :bosco :head-chef]}
    :conclusion [:has-skill :bosco :cook]}

   ;; 2. IF Bosco can cook THEN Bosco can work as a kitchen hand.
   {:name :cook-can-assist 
    :conditions #{[:has-skill :bosco :cook]}
    :conclusion [:has-skill :bosco :kitchen-hand]}

   ;; 3. IF Bosco can work as a kitchen hand AND is available on Monday
   ;; THEN Bosco can work Monday's kitchen-hand shift.
   {:name :can-work-kitchen-mon
    :conditions #{[:has-skill :bosco :kitchen-hand]
                  [:available :bosco :mon]}
    :conclusion [:can-work :bosco :mon :kitchen-hand]}])


(def facts
 "What we know at the start. Note the #{...}: this is a SET."
  #{[:has-skill :bosco :head-chef]
    [:available :bosco :mon]})


;;------------------------------------------------------------------
;; Forward chaining: from a question to the facts
;;------------------------------------------------------------------
(defn known?
  "Returns True if `fact` is one of the `facts` we know."
  [facts fact]
  (contains? facts fact))


(defn rule-applies?
 "True if EVERY condition of `rule` is already a known fact.
  Only such a rule may fire."
  [facts rule]
  (every? (fn [condition] (known? facts condition))
          (:conditions rule)))



;;------------------------------------------------------------------
;;One round of forward chaining is a pipeline with four stages. Here is the code,
;; then the same pipeline drawn with the actual data flowing through it in round 1: 
;;------------------------------------------------------------------
(defn fire-once
  "One round of forward chaining. 
  Returns the set of NEW facts produced by firing every rule that
  applies to `facts`. Conclusions we already know are left out, so an
  empty set means: nothing new can be derived."
  [rules facts]
  (->> rules
       ;; 1. keep only the rules whose conditions all hold
       (filter (fn [rule] (rule-applies? facts rule)))
       
       ;; 2. Take the conclusio of the rule
       (map :conclusion)

       ;; 3. drop conclusions that are facts already
       (remove (fn [conclusion] (known? facts conclusion)))

       ;; 4. Collect what is left in a set
       set))

;; Repeat until nothing changes: forward-chain
;; That is fire, add, repeat until empty.
;; loop/recur is Clojure’s way to write such a repetition without mutable variables:
;; - (loop [known facts] …) starts a loop with one loop variable, known, beginning as the starting facts.
;; - (recur x) jumps back to the top of the loop with known now equal to x.
;; - The loop always ends: every round either adds at least one new fact or stops,
;;   and the rules can only ever produce a limited number of different conclusions.
(defn forward-chain
  "Forward chaining: repeats `fire-once`, adding each round's new
  facts to what we know, until a round produces nothing new.
  Returns the final set of facts (the 'fixed point')."
  [rules facts]
  (loop [known facts]
    (let [new-facts (fire-once rules known)]
      (if (empty? new-facts)
        known
        (recur (into known new-facts))))))


;;------------------------------------------------------------------
;; Backward chaining: from a question to the facts
;; Starts from a question (a goal) and works backwards: “Is this a fact?
;; If not, which rule concludes it? Then can I prove each of that rule’s conditions?”
;; Each condition becomes a new, smaller goal, until every branch ends in a known fact or fails.
;;------------------------------------------------------------------

(defn rules-concluding
  "Return all rules whose 'conclusion' is same as the goal for example '[:has-skill :bosco :kitchen-hand]'
   These are the only the only rules that could help prove it"
  [rules goal]
  (filter (fn [rule] (= goal (:conclusion rule))) rules))


;;------------------------------------------------------------------
;; REPL tests
;;------------------------------------------------------------------

(comment
  (filter even? (range 10))
  ;; => (0 2 4 6 8)

  (every? even? [2 4 6 8])
  ;; => true

  (every? #{1 2 3} [1 2 3])
  ;; => true

  (every? #{1 2 3} [1 2 3 4])
  ;; => false

  (every? #{1 2 3 4} [1 2 3])
  ;; => true

  (every? #{:a :b :c} [:b :a :b])
  ;; => true

  (every? #{:a :b :c} [:b :a :b :e])
  ;; => false

  (#{:a :b :c} :a)
  ;; => :a

  (#{:a :b :c} :e)
  ;; => nil

  (known? [:a :b :c] :d)
  ;; => false

  (known? facts [:has :skil :bosco :cook])
  ;; => false

  (known? facts [:available :bosco :mon])
  ;; => false

  (known? facts [:has :skil :bosco :head-chef])

  (first rules)
  ;; => {:name :chef-can-cook,
  ;;     :conditions #{[:has-skill :bosco :head-chef]},
  ;;     :conclusion [:has-skill :bosco :cook]}


  (rule-applies? facts (first rules))
  (rule-applies? facts (second rules))

  
  (every? facts (:conditions (first rules)))

  (type facts)
  ;; => clojure.lang.PersistentHashSet
  

  (rule-applies? facts (first rules))
  ;; => true

  (rule-applies? facts (second rules))
  ;; => false

  ;; Each round adds the new facts to what we know (with into) and fires again.

  ;; Round 1
  ;; Initial facts:
  facts
  ;; => #{[:available :bosco :mon]
  ;;      [:has-skill :bosco :head-chef]}

  ;; Check which conditions in rules is not a fact
  ;; [:has-skill :bosco :cook]
  (fire-once rules facts)
  ;; => #{[:has-skill :bosco :cook]}

  ;; Round 1: Add the condtion to the facts
  (def round-1 (into facts (fire-once rules facts)))
  ;; => #'rota.chaining/round-1

  ;; After adding to facts, round-1 should have the condition [:has-skill :bosco :cook]
  ;; as a new fact
  round-1
  ;; => #{[:available :bosco :mon]
  ;;      [:has-skill :bosco :cook]
  ;;      [:has-skill :bosco :head-chef]}

  ;; Round 2
  ;; Initial facts are round-1
  
  ;; Check which condition in rules is not a fact
  (fire-once rules round-1)
  ;; => #{[:has-skill :bosco :kitchen-hand]}

  ;; Round 2: Add the condtion to the latest facts (round-1)
  (def round-2 (into round-1 (fire-once rules round-1)))
  ;; => #'rota.chaining/round-2

  ;; After adding to facts, round-2 should have the condition [:has-skill :bosco :kitchen-hand]
  ;; as a new fact
  round-2
  ;; => #{[:available :bosco :mon]
  ;;      [:has-skill :bosco :cook]
  ;;      [:has-skill :bosco :kitchen-hand]
  ;;      [:has-skill :bosco :head-chef]}
  

  ;; Check which condition in rules is not a fact
  (fire-once rules round-2)
  ;; => #{[:can-work :bosco :mon :kitchen-hand]}

  
  ;; Round 3: Add the condtion to the latest facts (round-2)
  (def round-3 (into round-2 (fire-once rules round-2)))
  ;; => #'rota.chaining/round-3

  round-3
  ;; => #{[:can-work :bosco :mon :kitchen-hand]
  ;;      [:available :bosco :mon]
  ;;      [:has-skill :bosco :cook]
  ;;      [:has-skill :bosco :kitchen-hand]
  ;;      [:has-skill :bosco :head-chef]}


  ;; Round 4: Check which condition in rules is not a fact
  ;; ; nothing new: fixed point
  (fire-once rules round-3)
  ;; => #{}


  ;;  The above steps have an obvious pattern: fire, add, repeat until empty. 

  ;; The CLojure way is loop/recur
  (forward-chain rules facts)
  ;; => #{[:can-work :bosco :mon :kitchen-hand]
  ;;      [:available :bosco :mon]
  ;;      [:has-skill :bosco :cook]
  ;;      [:has-skill :bosco :kitchen-hand]
  ;;      [:has-skill :bosco :head-chef]}

  ;; Obviously the the results of the manuls steps round-3
  ;; are equal to the resutls of the forward chain 
  (= round-3 (forward-chain rules facts))
  ;; => true



  ;; All rules whose conclusion is exactly `goal`
  (rules-concluding rules [:has-skill :bosco :kitchen-hand])
  ;; => ({:name :cook-can-assist,
  ;;      :conditions #{[:has-skill :bosco :cook]},
  ;;      :conclusion [:has-skill :bosco :kitchen-hand]})

  (map :name (rules-concluding rules [:has-skill :bosco :kitchen-hand]))
  ;; => (:cook-can-assist)

  (map :name (rules-concluding rules [:has-skill :bosco :cook]))
  ;; => (:chef-can-cook)

  ;Nothing if there is no rule that concludes an unknown rule
  (map :name (rules-concluding rules [:availab :bosco :mon]))
  ;; => ()
  
  )
