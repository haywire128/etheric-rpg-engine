(ns aethel.playtest
  "Pure headless playtest engine, combinatorial genesis fuzzer, 11-invariant oracle, dual-channel formatter, and deterministic replay verifier."
  (:require [clojure.set :as set]
            [clojure.spec.alpha :as s]
            [clojure.string :as string]))

(def canonical-dream-axes
  "Ordered vector of the six canonical dream genesis axes."
  [:identity :station :inventory :companion :boons :aptitudes])

(def canonical-input-modes
  "Ordered vector of the four canonical genesis input modes."
  [:explicit :impression :skip :one-shot])

(def canonical-intent-classes
  "Ordered vector of the seven canonical player intent classes."
  [:explore :social :combat :craft :rest :travel :meta-focus])

(def canonical-clock-zooms
  "Ordered vector of the five canonical clock zoom increments in minutes."
  [0 15 240 10080 129600])

(def canonical-fault-modes
  "Ordered vector of the five injectable fault classes for rollback fuzzing."
  [:malformed-edn :sandbox-error :critic-rejection :schema-drift :timeout-stall])

(def canonical-turn-horizons
  "Ordered vector of turn horizon checkpoints exercised during stress sweeps."
  [1 50 500])

(def context-fact-ceiling
  "Hard upper bound on retained context facts enforcing constant-size context."
  64)

(def max-fault-retries
  "Maximum self-repair retries permitted on an injected turn fault."
  3)

(def default-motif-cooldown
  "Minimum turn interval required before repeating a narrative motif."
  3)

(def forbidden-prose-tokens
  "Exact diagnostic token substrings prohibited from appearing in Channel A prose."
  ["ExceptionInfo" "StackTrace" "[:fault/" "NullPointerException" "ClassCastException"])

(def default-locale-hierarchy
  "Immutable locale-to-facet taxonomy used for pure three-arity isa? checks."
  (-> (make-hierarchy)
      (derive :locale/cemetery :facet/hallowed)
      (derive :locale/cemetery :facet/undead-haunt)
      (derive :locale/crypt :facet/hallowed)
      (derive :locale/crypt :facet/undead-haunt)
      (derive :locale/sanctuary :facet/hallowed)
      (derive :locale/hearth-inn :facet/cozy)
      (derive :locale/market-square :facet/civilized)
      (derive :locale/citadel-hall :facet/sovereign)
      (derive :locale/border-road :facet/wild)
      (derive :facet/undead-haunt :facet/ominous)))

(def canonical-archetype-seeds
  "Compact definitions for the ten canonical multi-turn playtest archetypes."
  [{:archetype-id :archetype/full-skip
    :world-seed 20001 :axis-mask 0 :input-mode :skip
    :initial-focus :focus/open-road :initial-zone :locale/border-road
    :target-horizon 2 :companions #{} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Skip dream and wake on the border road." :intent :explore :clock-delta 0 :fault-mode :none}
                     {:text "Walk the quiet ridge path." :intent :explore :clock-delta 15 :fault-mode :none}]}
   {:archetype-id :archetype/one-shot
    :world-seed 20002 :axis-mask 63 :input-mode :one-shot
    :initial-focus :focus/grand-odyssey :initial-zone :locale/market-square
    :target-horizon 2 :companions #{:companion/sera} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Declare complete six-axis identity in one shot." :intent :social :clock-delta 0 :fault-mode :none}
                     {:text "Greet guild stewards at the square." :intent :social :clock-delta 15 :fault-mode :none}]}
   {:archetype-id :archetype/op-prodigy
    :world-seed 20003 :axis-mask 63 :input-mode :explicit
    :initial-focus :focus/arcane-mastery :initial-zone :locale/border-road
    :target-horizon 3 :companions #{} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Awaken as an arcane prodigy with full boons." :intent :meta-focus :clock-delta 0 :fault-mode :none}
                     {:text "Force a reckless arcane duel at the crossing." :intent :combat :clock-delta 15 :fault-mode :none :risk-action? true}
                     {:text "Reforge the cracked focus ring." :intent :craft :clock-delta 240 :fault-mode :none}]}
   {:archetype-id :archetype/humble-merchant
    :world-seed 20004 :axis-mask 7 :input-mode :explicit
    :initial-focus :focus/market-trade :initial-zone :locale/market-square
    :target-horizon 3 :companions #{} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Open the spice stall at dawn." :intent :social :clock-delta 0 :fault-mode :none}
                     {:text "Weigh saffron and ledger coin." :intent :craft :clock-delta 15 :fault-mode :none}
                     {:text "Negotiate a modest caravan tally." :intent :social :clock-delta 240 :fault-mode :none}]}
   {:archetype-id :archetype/romance-climber
    :world-seed 20005 :axis-mask 9 :input-mode :impression
    :initial-focus :focus/courtship :initial-zone :locale/hearth-inn
    :target-horizon 3 :companions #{:companion/lyra} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Share lantern warmth with Lyra." :intent :social :clock-delta 0 :fault-mode :none}
                     {:text "Exchange quiet vows by the gallery." :intent :social :clock-delta 15 :fault-mode :none}
                     {:text "Rest beside the hearth fire." :intent :rest :clock-delta 240 :fault-mode :none}]}
   {:archetype-id :archetype/family-builder
    :world-seed 20006 :axis-mask 11 :input-mode :explicit
    :initial-focus :focus/homestead :initial-zone :locale/hearth-inn
    :target-horizon 3 :companions #{:companion/tomas} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Settle the timber lease with Tomas." :intent :craft :clock-delta 0 :fault-mode :none}
                     {:text "Raise the roof beams over a full week." :intent :craft :clock-delta 10080 :fault-mode :none}
                     {:text "Host a quiet supper indoors." :intent :rest :clock-delta 15 :fault-mode :none}]}
   {:archetype-id :archetype/nation-builder
    :world-seed 20007 :axis-mask 50 :input-mode :explicit
    :initial-focus :focus/sovereign-realm :initial-zone :locale/citadel-hall
    :target-horizon 3 :companions #{:companion/alden} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Convene the provincial council." :intent :social :clock-delta 0 :fault-mode :none}
                     {:text "Charter the northern road across a season." :intent :meta-focus :clock-delta 129600 :fault-mode :none :new-simula-nodes [:simula/northern-charter]}
                     {:text "Audit regional grain stores." :intent :craft :clock-delta 240 :fault-mode :none}]}
   {:archetype-id :archetype/chaotic-gremlin
    :world-seed 20008 :axis-mask 37 :input-mode :impression
    :initial-focus :focus/mischief :initial-zone :locale/market-square
    :target-horizon 4 :companions #{} :dormant-arcs #{} :conditional-effects []
    :scripted-turns [{:text "Tumble out of a market cart." :intent :explore :clock-delta 0 :fault-mode :none}
                     {:text "Poke the unstable clockwork stall." :intent :explore :clock-delta 15 :fault-mode :malformed-edn}
                     {:text "Juggle alchemical vials in the alley." :intent :craft :clock-delta 15 :fault-mode :sandbox-error}
                     {:text "Propose an absurd rooftop guild." :intent :social :clock-delta 15 :fault-mode :critic-rejection :new-simula-nodes [:simula/rooftop-guild]}]}
   {:archetype-id :archetype/cozy-op-refuser
    :world-seed 20009 :axis-mask 49 :input-mode :explicit
    :initial-focus :focus/cozy-hearth :initial-zone :locale/hearth-inn
    :target-horizon 3 :companions #{:companion/pip}
    :dormant-arcs #{:arc/dormant-dragon-war :arc/dormant-crown-crisis}
    :conditional-effects []
    :scripted-turns [{:text "Refuse imperial summons and brew chamomile tea." :intent :rest :clock-delta 0 :fault-mode :none}
                     {:text "Bake honey scones while ignoring distant war horns." :intent :craft :clock-delta 15 :fault-mode :none}
                     {:text "Read quietly beside Pip in the warm parlor." :intent :rest :clock-delta 240 :fault-mode :none}]}
   {:archetype-id :archetype/hallowed-cemetery-t500
    :world-seed 20010 :axis-mask 21 :input-mode :explicit
    :initial-focus :focus/relic-vigil :initial-zone :locale/hearth-inn
    :target-horizon 500 :companions #{} :dormant-arcs #{}
    :conditional-effects [{:id :effect/hallowed-blade :trigger-facet :facet/hallowed :cue-token :cue/silver-resonance :active? true}]
    :scripted-turns [{:text "Gird the hallowed blade before departure." :intent :meta-focus :clock-delta 0 :fault-mode :none}
                     {:text "Enter the old cemetery gates at turn five hundred." :intent :travel :clock-delta 15 :fault-mode :none :target-locale :locale/cemetery :jump-to-turn 500}
                     {:text "Walk between the weathered headstones." :intent :explore :clock-delta 15 :fault-mode :none}]}])

(s/def ::non-blank-str (s/and string? #(not (string/blank? %))))
(s/def ::seed-id qualified-keyword?)
(s/def ::archetype-id qualified-keyword?)
(s/def ::world-seed nat-int?)
(s/def ::rng-seed nat-int?)
(s/def ::axis-mask (s/int-in 0 64))
(s/def ::dream-axis (set canonical-dream-axes))
(s/def ::active-axes (s/coll-of ::dream-axis :kind set?))
(s/def ::input-mode (set canonical-input-modes))
(s/def ::intent (set canonical-intent-classes))
(s/def ::fault-mode (into #{:none} canonical-fault-modes))
(s/def ::clock-delta nat-int?)
(s/def ::risk-action? boolean?)
(s/def ::target-locale qualified-keyword?)
(s/def ::target-posture #{:standing :seated :guarded :kneeling :resting :traveling})
(s/def ::jump-to-turn pos-int?)
(s/def ::new-simula-nodes (s/coll-of qualified-keyword? :kind vector?))
(s/def ::text ::non-blank-str)

(s/def ::turn-directive
  (s/keys :req-un [::text]
          :opt-un [::intent ::clock-delta ::fault-mode ::risk-action?
                   ::target-locale ::target-posture ::jump-to-turn ::new-simula-nodes]))

(s/def ::player-input
  (s/or :text ::non-blank-str :directive ::turn-directive))

(s/def ::scripted-turns (s/coll-of ::player-input :kind vector?))

(s/def ::genesis-spec
  (s/keys :req-un [::seed-id ::world-seed ::axis-mask ::active-axes ::input-mode ::scripted-turns]))

(s/def ::id qualified-keyword?)
(s/def ::trigger-facet qualified-keyword?)
(s/def ::cue-token qualified-keyword?)
(s/def ::active? boolean?)

(s/def ::conditional-effect
  (s/keys :req-un [::id ::trigger-facet ::cue-token ::active?]))

(s/def ::conditional-effects (s/coll-of ::conditional-effect :kind vector?))
(s/def ::initial-focus qualified-keyword?)
(s/def ::initial-zone qualified-keyword?)
(s/def ::target-horizon pos-int?)
(s/def ::companions (s/coll-of qualified-keyword? :kind set?))
(s/def ::dormant-arcs (s/coll-of qualified-keyword? :kind set?))

(s/def ::archetype-seed-row
  (s/keys :req-un [::archetype-id ::world-seed ::axis-mask ::input-mode
                   ::initial-focus ::initial-zone ::target-horizon
                   ::companions ::dormant-arcs ::conditional-effects ::scripted-turns]))

(s/def ::archetype-scenario
  (s/keys :req-un [::archetype-id ::seed-id ::world-seed ::axis-mask ::active-axes
                   ::input-mode ::initial-focus ::initial-zone ::target-horizon
                   ::companions ::dormant-arcs ::conditional-effects ::scripted-turns]))

(s/def ::parents (s/map-of qualified-keyword? (s/coll-of qualified-keyword? :kind set?)))
(s/def ::descendants (s/map-of qualified-keyword? (s/coll-of qualified-keyword? :kind set?)))
(s/def ::ancestors (s/map-of qualified-keyword? (s/coll-of qualified-keyword? :kind set?)))
(s/def ::hierarchy-map (s/keys :req-un [::parents ::descendants ::ancestors]))

(s/def ::fact-id qualified-keyword?)
(s/def ::turn nat-int?)
(s/def ::priority (s/int-in 1 11))
(s/def ::context-fact (s/keys :req-un [::fact-id ::turn ::priority]))
(s/def ::context-facts (s/coll-of ::context-fact :kind vector?))
(s/def ::context-fact-count nat-int?)
(s/def ::phase #{:dream :awake})
(s/def ::epoch-minutes nat-int?)
(s/def ::posture ::target-posture)
(s/def ::zone qualified-keyword?)
(s/def ::narrator-id qualified-keyword?)
(s/def ::pronouns #{:they-them :she-her :he-him :second-person})
(s/def ::folly-debt nat-int?)
(s/def ::motif-history (s/map-of qualified-keyword? nat-int?))
(s/def ::simula-nodes (s/coll-of qualified-keyword? :kind set?))
(s/def ::entailments (s/coll-of ::dream-axis :kind set?))
(s/def :player/foreground-focus
  (s/or :structured (s/and map? #(contains? % :arc))
        :arc-id keyword?
        :label (s/and string? #(not (string/blank? %)))))
(s/def ::locale-hierarchy ::hierarchy-map)

(s/def ::session-snapshot
  (s/keys :req [:player/foreground-focus]
          :req-un [::seed-id ::world-seed ::rng-seed ::turn ::phase ::axis-mask
                   ::active-axes ::input-mode ::epoch-minutes ::posture ::zone
                   ::companions ::narrator-id ::pronouns ::folly-debt
                   ::motif-history ::simula-nodes ::context-facts
                   ::context-fact-count ::dormant-arcs ::entailments
                   ::conditional-effects ::locale-hierarchy]))

(s/def ::horizon-jump pos-int?)
(s/def ::epoch-delta nat-int?)
(s/def ::zone-after qualified-keyword?)
(s/def ::posture-after ::posture)
(s/def ::added-simula-nodes (s/coll-of qualified-keyword? :kind set?))
(s/def ::fired-effect-ids (s/coll-of qualified-keyword? :kind set?))
(s/def ::sensory-cues (s/coll-of qualified-keyword? :kind set?))

(s/def ::event-delta
  (s/keys :req-un [::epoch-delta ::zone-after ::posture-after ::added-simula-nodes ::fired-effect-ids]
          :opt-un [::horizon-jump]))

(s/def ::ok? boolean?)
(s/def ::attempts nat-int?)
(s/def ::injected-fault ::fault-mode)
(s/def ::recovered? boolean?)
(s/def ::inflection-halted? boolean?)
(s/def ::focus qualified-keyword?)

(s/def ::dev-trace
  (s/keys :req-un [::turn ::phase ::epoch-minutes ::zone ::focus
                   ::context-fact-count ::injected-fault ::attempts
                   ::recovered? ::inflection-halted? ::fired-effect-ids ::ok?]))

(s/def ::input ::player-input)
(s/def ::delta ::event-delta)
(s/def ::trace ::dev-trace)

(s/def ::event-entry
  (s/keys :req-un [::turn ::input ::rng-seed ::delta ::trace]))

(s/def ::event-log (s/coll-of ::event-entry :kind vector?))

(s/def ::session
  (s/keys :req [:player/foreground-focus]
          :req-un [::seed-id ::world-seed ::rng-seed ::turn ::phase ::axis-mask
                   ::active-axes ::input-mode ::epoch-minutes ::posture ::zone
                   ::companions ::narrator-id ::pronouns ::folly-debt
                   ::motif-history ::simula-nodes ::context-facts
                   ::context-fact-count ::dormant-arcs ::entailments
                   ::conditional-effects ::locale-hierarchy ::event-log]))

(s/def ::seed-or-spec
  (s/or :world-seed ::world-seed
        :session ::session
        :archetype ::archetype-scenario
        :genesis ::genesis-spec))

(s/def ::detail-scalar
  (s/or :kw keyword? :int integer? :str string? :bool boolean?))

(s/def ::detail-val
  (s/or :scalar ::detail-scalar
        :set (s/coll-of ::detail-scalar :kind set?)
        :vec (s/coll-of ::detail-scalar :kind vector?)))

(s/def ::detail (s/map-of keyword? ::detail-val))
(s/def ::invariant (s/int-in 1 12))
(s/def ::reason qualified-keyword?)
(s/def ::failure (s/keys :req-un [::invariant ::reason ::detail]))
(s/def ::failures (s/coll-of ::failure :kind vector?))
(s/def ::invariants-checked (s/coll-of ::invariant :kind vector?))

(s/def ::audit-result
  (s/keys :req-un [::ok? ::invariants-checked ::failures]))

(s/def ::prev-state ::session-snapshot)
(s/def ::next-state ::session-snapshot)
(s/def ::projection-facts (s/coll-of qualified-keyword? :kind set?))
(s/def ::authorized-facts (s/coll-of qualified-keyword? :kind set?))
(s/def ::authorized-changes (s/coll-of #{:posture :zone :companions} :kind set?))
(s/def ::voice-count pos-int?)
(s/def ::emitted-pronouns ::pronouns)
(s/def ::narrator (s/keys :req-un [::narrator-id ::voice-count ::pronouns ::emitted-pronouns]))
(s/def ::binding-folly-applied? boolean?)
(s/def ::motifs-used (s/coll-of qualified-keyword? :kind vector?))
(s/def ::motif-cooldown nat-int?)
(s/def ::friction (s/keys :req-un [::binding-folly-applied? ::risk-action? ::motifs-used ::motif-cooldown]))
(s/def ::node-id qualified-keyword?)
(s/def ::critic-a-approved? boolean?)
(s/def ::critic-b-approved? boolean?)
(s/def ::committed? boolean?)
(s/def ::simula-proposal (s/keys :req-un [::node-id ::critic-a-approved? ::critic-b-approved? ::committed?]))
(s/def ::simula-proposals (s/coll-of ::simula-proposal :kind vector?))
(s/def ::rolled-back? boolean?)
(s/def ::rollback-state-identical? boolean?)
(s/def ::leaked-error-tokens (s/coll-of string? :kind set?))
(s/def ::fault-report (s/keys :req-un [::injected-fault ::attempts ::rolled-back? ::recovered? ::rollback-state-identical? ::leaked-error-tokens]))
(s/def ::delta-minutes integer?)
(s/def ::inflection-triggered? boolean?)
(s/def ::halted-for-inflection? boolean?)
(s/def ::clock (s/keys :req-un [::delta-minutes ::inflection-triggered? ::halted-for-inflection?]))
(s/def ::required-axes ::active-axes)
(s/def ::satisfied-axes ::active-axes)
(s/def ::turn-one-entailments (s/keys :req-un [::required-axes ::satisfied-axes]))
(s/def ::active-focus qualified-keyword?)
(s/def ::scene-focus qualified-keyword?)
(s/def ::hijacked-by-dormant? boolean?)
(s/def ::dormant-arcs-activated (s/coll-of qualified-keyword? :kind set?))
(s/def ::focus-verdict (s/keys :req-un [::active-focus ::scene-focus ::hijacked-by-dormant? ::dormant-arcs-activated]))
(s/def ::hierarchy ::hierarchy-map)
(s/def ::conditional-verdict (s/keys :req-un [::zone ::fired-effect-ids ::sensory-cues ::hierarchy]))
(s/def ::channel-a ::non-blank-str)
(s/def ::channel-b ::dev-trace)

(s/def ::turn-record
  (s/keys :req-un [::turn ::prev-state ::next-state ::projection-facts ::authorized-facts
                   ::authorized-changes ::narrator ::friction ::simula-proposals
                   ::fault-report ::clock ::turn-one-entailments ::focus-verdict
                   ::conditional-verdict ::channel-a ::channel-b]))

(s/def ::dream-step-fn fn?)
(s/def ::awake-step-fn fn?)
(s/def ::step-fn fn?)
(s/def ::attempt nat-int?)
(s/def ::step-opts (s/keys :opt-un [::dream-step-fn ::awake-step-fn ::step-fn ::attempt ::rng-seed]))

(s/def ::status #{:ok :fault})
(s/def ::fault-type ::fault-mode)
(s/def ::step-outcome
  (s/keys :req-un [::status]
          :opt-un [::fault-type ::next-state ::projection-facts ::authorized-facts
                   ::authorized-changes ::narrator ::friction ::simula-proposals
                   ::clock ::turn-one-entailments ::focus-verdict ::conditional-verdict
                   ::channel-a ::delta ::leaked-error-tokens]))

(s/def ::audit ::audit-result)
(s/def ::turn-output
  (s/keys :req-un [::session ::channel-a ::channel-b ::audit]))

(s/def ::matrix (s/coll-of ::genesis-spec :kind vector?))
(s/def ::archetypes (s/coll-of ::archetype-scenario :kind vector?))
(s/def ::fault-modes (s/coll-of ::fault-mode :kind vector?))
(s/def ::turn-horizons (s/coll-of pos-int? :kind vector?))
(s/def ::runner-fn fn?)
(s/def ::sweep-config
  (s/keys :opt-un [::matrix ::archetypes ::fault-modes ::turn-horizons ::runner-fn]))

(s/def ::failed-case
  (s/keys :req-un [::seed-id ::world-seed ::event-log ::failures]))

(s/def ::passed? boolean?)
(s/def ::total-runs nat-int?)
(s/def ::total-turns nat-int?)
(s/def ::failed-cases (s/coll-of ::failed-case :kind vector?))
(s/def ::max-context-facts nat-int?)

(s/def ::sweep-result
  (s/keys :req-un [::passed? ::total-runs ::total-turns ::failed-cases ::max-context-facts]))

(s/def ::dual-channel-payload (s/keys :req-un [::channel-a ::channel-b]))
(s/def ::trace? (s/nilable boolean?))
(s/def ::format-opts (s/keys :opt-un [::trace?]))
(s/def ::identical? boolean?)
(s/def ::final-state ::session)
(s/def ::traces (s/coll-of ::dev-trace :kind vector?))
(s/def ::replay-result (s/keys :req-un [::identical? ::final-state ::traces]))
(s/def ::replay-step-arg (s/nilable (s/or :fn fn? :opts ::step-opts)))
(s/def ::fired-summary (s/keys :req-un [::fired-effect-ids ::sensory-cues]))
(s/def ::turns nat-int?)
(s/def ::scenario-run-summary
  (s/keys :req-un [::turns ::max-context-facts]
          :opt-un [::failed-case]))

(s/fdef next-prng
  :args (s/cat :seed integer?)
  :ret ::rng-seed)

(defn- ^:pure next-prng
  "Advances a deterministic pure linear congruential generator by one step."
  [seed]
  (let [non-neg (if (neg? seed) (-' seed) seed)]
    (mod (+' (*' 1103515245 non-neg) 12345) 2147483648)))

(s/fdef pad-two-digits
  :args (s/cat :n ::axis-mask)
  :ret ::non-blank-str)

(defn- ^:pure pad-two-digits
  "Formats a bitmask integer in 0..63 as a two-character zero-padded string."
  [n]
  (if (< n 10)
    (str "0" n)
    (str n)))

(s/fdef has-control-chars?
  :args (s/cat :s string?)
  :ret boolean?)

(defn- ^:pure has-control-chars?
  "Returns true when a string contains disallowed ASCII control characters."
  [s]
  (boolean
   (some (fn [ch]
           (let [code (int ch)]
             (and (< code 32)
                  (not= ch \newline)
                  (not= ch \tab))))
         s)))

(s/fdef mask->axes
  :args (s/cat :mask ::axis-mask)
  :ret ::active-axes)

(defn- ^:pure mask->axes
  "Decodes a 6-bit mask in 0..63 into its set of active canonical dream axes."
  [mask]
  (reduce-kv (fn [acc idx axis]
               (if (bit-test mask idx)
                 (conj acc axis)
                 acc))
             #{}
             canonical-dream-axes))

(s/fdef genesis-entry
  :args (s/cat :mask ::axis-mask :mode ::input-mode :mode-idx (s/int-in 0 4))
  :ret ::genesis-spec)

(defn- ^:pure genesis-entry
  "Builds one deterministic genesis test specification for a mask and input mode."
  [mask mode mode-idx]
  (let [axes (mask->axes mask)
        seed-id (keyword "genesis" (str "m" (pad-two-digits mask) "-" (name mode)))
        world-seed (+' 10000 (*' mask 16) mode-idx)
        wake-text (str "Genesis wake mode " (name mode) " with " (count axes) " active axes.")]
    {:seed-id seed-id
     :world-seed world-seed
     :axis-mask mask
     :active-axes axes
     :input-mode mode
     :scripted-turns [{:text wake-text
                       :intent :explore
                       :clock-delta 0
                       :fault-mode :none}]}))

(s/fdef hydrate-archetype
  :args (s/cat :row ::archetype-seed-row)
  :ret ::archetype-scenario)

(defn- ^:pure hydrate-archetype
  "Expands a compact canonical archetype definition into a full scenario map."
  [row]
  (assoc row
         :seed-id (:archetype-id row)
         :active-axes (mask->axes (:axis-mask row))))

(s/fdef session-snapshot
  :args (s/cat :session ::session)
  :ret ::session-snapshot)

(defn- ^:pure session-snapshot
  "Extracts the state snapshot of a session without its nested event log."
  [session]
  (dissoc session :event-log))

(s/fdef bound-context-facts
  :args (s/cat :existing ::context-facts :incoming ::context-facts)
  :ret ::context-facts)

(defn- ^:pure bound-context-facts
  "Merges incoming context facts and enforces the hard context-fact ceiling."
  [existing incoming]
  (let [combined (into (vec existing) incoming)
        excess (- (count combined) context-fact-ceiling)]
    (if (pos? excess)
      (subvec combined excess)
      combined)))

(s/fdef compute-fired-effects
  :args (s/cat :hierarchy ::hierarchy-map :zone ::zone :effects ::conditional-effects)
  :ret ::fired-summary)

(defn- ^:pure compute-fired-effects
  "Evaluates active conditional effects against a locale via three-arity isa?."
  [hierarchy zone effects]
  (reduce (fn [acc {:keys [id trigger-facet cue-token active?]}]
            (if (and active? (isa? hierarchy zone trigger-facet))
              (-> acc
                  (update :fired-effect-ids conj id)
                  (update :sensory-cues conj cue-token))
              acc))
          {:fired-effect-ids #{} :sensory-cues #{}}
          effects))

(s/fdef select-clean-motif
  :args (s/cat :turn pos-int? :motif-history ::motif-history :rng-seed ::rng-seed)
  :ret qualified-keyword?)

(defn- ^:pure select-clean-motif
  "Selects a narrative motif whose cooldown window has elapsed."
  [turn motif-history rng-seed]
  (let [pool [:motif/lantern-haze :motif/rain-eaves :motif/iron-bell
              :motif/cedar-smoke :motif/stone-echo :motif/silver-frost]
        start (mod rng-seed (count pool))
        ordered (concat (drop start pool) (take start pool))]
    (or (first (filter (fn [m]
                         (let [last-used (get motif-history m)]
                           (or (nil? last-used)
                               (>= (- turn last-used) default-motif-cooldown))))
                       ordered))
        (keyword "motif" (str "turn-" turn)))))

(s/fdef fault-fail-threshold
  :args (s/cat :fault-mode ::fault-mode)
  :ret (s/int-in 0 3))

(defn- ^:pure fault-fail-threshold
  "Returns the deterministic number of injected failures before self-repair."
  [fault-mode]
  (case fault-mode
    :none 0
    :malformed-edn 1
    :sandbox-error 1
    :schema-drift 1
    :critic-rejection 2
    :timeout-stall 2))

(s/fdef build-channel-a-prose
  :args (s/cat :zone ::zone :focus ::focus :cues ::sensory-cues :text ::non-blank-str)
  :ret ::non-blank-str)

(defn- ^:pure build-channel-a-prose
  "Renders clean diegetic Channel A prose from grounded state and sensory cues."
  [zone focus cues text]
  (let [cue-clause (if (seq cues)
                     (str " Sensory resonance: "
                          (string/join ", " (sort (map name cues)))
                          ".")
                     "")]
    (str "[" (name zone) " | " (name focus) "] " text cue-clause)))

(s/fdef normalize-turn-input
  :args (s/cat :player-input ::player-input)
  :ret ::turn-directive)

(defn- ^:pure normalize-turn-input
  "Normalizes string or map player input into a validated turn directive."
  [player-input]
  (cond
    (string? player-input)
    (do
      (when (or (string/blank? player-input) (has-control-chars? player-input))
        (throw (ex-info "Invalid player input string"
                        {:type :invalid-player-input :reason :blank-or-control-chars})))
      {:text player-input :intent :explore :clock-delta 15 :fault-mode :none})

    (map? player-input)
    (let [txt (:text player-input)]
      (when-not (and (string? txt) (not (string/blank? txt)) (not (has-control-chars? txt)))
        (throw (ex-info "Turn directive requires clean non-blank :text"
                        {:type :invalid-player-input :reason :invalid-text})))
      (merge {:intent :explore :clock-delta 15 :fault-mode :none} player-input))

    :else
    (throw (ex-info "Unsupported player input type"
                    {:type :invalid-player-input :reason :unsupported-type}))))

(s/fdef validate-step-opts
  :args (s/cat :opts (s/nilable ::step-opts))
  :ret ::step-opts)

(defn- ^:pure validate-step-opts
  "Validates optional step callback overrides and returns a normalized map."
  [opts]
  (when (and (some? opts) (not (map? opts)))
    (throw (ex-info "Step options must be a map or nil"
                    {:type :invalid-step-opts :reason :not-a-map})))
  (let [clean (or opts {})]
    (doseq [k [:dream-step-fn :awake-step-fn :step-fn]]
      (when (and (contains? clean k) (some? (get clean k)) (not (fn? (get clean k))))
        (throw (ex-info "Step callback option must be a function"
                        {:type :invalid-step-opts :key k}))))
    clean))

(s/fdef default-dream-step
  :args (s/cat :session ::session :directive ::turn-directive :opts ::step-opts)
  :ret ::step-outcome)

(defn- ^:pure default-dream-step
  "Executes the deterministic Turn-1 dream-to-awake transition with fault support."
  [session directive opts]
  (let [fault-mode (or (:fault-mode directive) :none)
        attempt (or (:attempt opts) 0)]
    (if (< attempt (fault-fail-threshold fault-mode))
      {:status :fault :fault-type fault-mode}
      (let [next-turn (inc (:turn session))
            rng (next-prng (or (:rng-seed opts) (:rng-seed session)))
            zone (or (:target-locale directive) (:zone session))
            motif (select-clean-motif next-turn (:motif-history session) rng)
            fired (compute-fired-effects (:locale-hierarchy session) zone (:conditional-effects session))
            facts (bound-context-facts (:context-facts session) [{:fact-id :fact/dream-wake :turn next-turn :priority 9}])
            next-snap (assoc (session-snapshot session)
                             :turn next-turn :phase :awake :rng-seed rng :zone zone
                             :entailments (:active-axes session)
                             :motif-history (assoc (:motif-history session) motif next-turn)
                             :context-facts facts :context-fact-count (count facts))
            auth-changes (if (not= zone (:zone session)) #{:zone} #{})
            focus (:player/foreground-focus next-snap)]
        {:status :ok :next-state next-snap
         :projection-facts #{:fact/dream-wake zone focus} :authorized-facts #{:fact/dream-wake zone focus}
         :authorized-changes auth-changes
         :narrator {:narrator-id (:narrator-id next-snap) :voice-count 1
                    :pronouns (:pronouns next-snap) :emitted-pronouns (:pronouns next-snap)}
         :friction {:binding-folly-applied? false :risk-action? false :motifs-used [motif] :motif-cooldown default-motif-cooldown}
         :simula-proposals []
         :clock {:delta-minutes 0 :inflection-triggered? false :halted-for-inflection? false}
         :turn-one-entailments {:required-axes (:active-axes session) :satisfied-axes (:active-axes session)}
         :focus-verdict {:active-focus focus :scene-focus focus :hijacked-by-dormant? false :dormant-arcs-activated #{}}
         :conditional-verdict {:zone zone :fired-effect-ids (:fired-effect-ids fired)
                               :sensory-cues (:sensory-cues fired) :hierarchy (:locale-hierarchy next-snap)}
         :channel-a (build-channel-a-prose zone focus (:sensory-cues fired) (:text directive))
         :delta {:epoch-delta 0 :zone-after zone :posture-after (:posture next-snap)
                 :added-simula-nodes #{} :fired-effect-ids (:fired-effect-ids fired)}
         :leaked-error-tokens #{}}))))

(s/fdef default-awake-step
  :args (s/cat :session ::session :directive ::turn-directive :opts ::step-opts)
  :ret ::step-outcome)

(defn- ^:pure default-awake-step
  "Executes a deterministic awake turn transition with Double-Critic and isa? cues."
  [session directive opts]
  (let [fault-mode (or (:fault-mode directive) :none)
        attempt (or (:attempt opts) 0)]
    (if (< attempt (fault-fail-threshold fault-mode))
      {:status :fault :fault-type fault-mode}
      (let [next-turn (inc (:turn session))
            rng (next-prng (or (:rng-seed opts) (:rng-seed session)))
            delta-min (or (:clock-delta directive) 15)
            inflection? (>= delta-min 10080)
            zone (or (:target-locale directive) (:zone session))
            posture (or (:target-posture directive) (:posture session))
            risk? (boolean (or (:risk-action? directive) (= :combat (:intent directive))))
            folly-debt (if risk? (inc (:folly-debt session)) (:folly-debt session))
            proposals (mapv (fn [nid] {:node-id nid :critic-a-approved? true :critic-b-approved? true :committed? true})
                            (or (:new-simula-nodes directive) []))
            added-nodes (set (map :node-id proposals))
            motif (select-clean-motif next-turn (:motif-history session) rng)
            fired (compute-fired-effects (:locale-hierarchy session) zone (:conditional-effects session))
            facts (bound-context-facts (:context-facts session) [{:fact-id (keyword "fact" (str "turn-" next-turn)) :turn next-turn :priority 5}])
            next-snap (assoc (session-snapshot session) :turn next-turn :phase :awake :rng-seed rng
                             :epoch-minutes (+' (:epoch-minutes session) delta-min) :zone zone :posture posture
                             :folly-debt folly-debt :simula-nodes (set/union (:simula-nodes session) added-nodes)
                             :motif-history (assoc (:motif-history session) motif next-turn)
                             :context-facts facts :context-fact-count (count facts))
            auth-changes (cond-> #{} (not= zone (:zone session)) (conj :zone) (not= posture (:posture session)) (conj :posture))
            focus (:player/foreground-focus next-snap)]
        {:status :ok :next-state next-snap :projection-facts #{zone focus} :authorized-facts #{zone focus :fact/world-ground}
         :authorized-changes auth-changes
         :narrator {:narrator-id (:narrator-id next-snap) :voice-count 1 :pronouns (:pronouns next-snap) :emitted-pronouns (:pronouns next-snap)}
         :friction {:binding-folly-applied? risk? :risk-action? risk? :motifs-used [motif] :motif-cooldown default-motif-cooldown}
         :simula-proposals proposals :clock {:delta-minutes delta-min :inflection-triggered? inflection? :halted-for-inflection? inflection?}
         :turn-one-entailments {:required-axes (:active-axes session) :satisfied-axes (:entailments session)}
         :focus-verdict {:active-focus focus :scene-focus focus :hijacked-by-dormant? false :dormant-arcs-activated #{}}
         :conditional-verdict {:zone zone :fired-effect-ids (:fired-effect-ids fired) :sensory-cues (:sensory-cues fired) :hierarchy (:locale-hierarchy next-snap)}
         :channel-a (build-channel-a-prose zone focus (:sensory-cues fired) (:text directive))
         :delta {:epoch-delta delta-min :zone-after zone :posture-after posture :added-simula-nodes added-nodes :fired-effect-ids (:fired-effect-ids fired)}
         :leaked-error-tokens #{}}))))

(s/fdef resolve-step-fn
  :args (s/cat :phase ::phase :opts ::step-opts)
  :ret fn?)

(defn- ^:pure resolve-step-fn
  "Resolves the active step function from phase-specific overrides or defaults."
  [phase opts]
  (if (= :dream phase)
    (or (:dream-step-fn opts) (:step-fn opts) default-dream-step)
    (or (:awake-step-fn opts) (:step-fn opts) default-awake-step)))

(s/fdef fast-forward-session
  :args (s/cat :session ::session :target-turn pos-int?)
  :ret ::session)

(defn- ^:pure fast-forward-session
  "Advances a session cleanly to one turn before a stress horizon with bounded context."
  [session target-turn]
  (let [checkpoint-turn (dec target-turn)]
    (if (<= checkpoint-turn (:turn session))
      session
      (let [gap (- checkpoint-turn (:turn session))
            seed-facts (mapv (fn [idx]
                               {:fact-id (keyword "fact" (str "horizon-" (- checkpoint-turn idx)))
                                :turn (- checkpoint-turn idx)
                                :priority 4})
                             (range (min context-fact-ceiling gap)))
            bounded (bound-context-facts (:context-facts session) seed-facts)]
        (assoc session
               :turn checkpoint-turn
               :phase :awake
               :entailments (:active-axes session)
               :epoch-minutes (+' (:epoch-minutes session) (*' gap 15))
               :rng-seed (next-prng (+' (:rng-seed session) gap))
               :context-facts bounded
               :context-fact-count (count bounded))))))

(s/fdef build-ok-turn-record
  :args (s/cat :prev-snap ::session-snapshot :outcome ::step-outcome
               :fault ::fault-mode :attempt nat-int?
               :rolled-back? boolean? :rollback-identical? boolean?)
  :ret ::turn-record)

(defn- ^:pure build-ok-turn-record
  "Assembles an auditable turn record from a successful step outcome."
  [prev-snap outcome fault attempt rolled-back? rollback-identical?]
  (let [next-snap (:next-state outcome)
        fired-ids (:fired-effect-ids (:conditional-verdict outcome))
        trace {:turn (:turn next-snap) :phase (:phase next-snap)
               :epoch-minutes (:epoch-minutes next-snap) :zone (:zone next-snap)
               :focus (:player/foreground-focus next-snap)
               :context-fact-count (:context-fact-count next-snap)
               :injected-fault fault :attempts attempt
               :recovered? true :inflection-halted? (:halted-for-inflection? (:clock outcome))
               :fired-effect-ids fired-ids :ok? true}]
    {:turn (:turn next-snap) :prev-state prev-snap :next-state next-snap
     :projection-facts (:projection-facts outcome) :authorized-facts (:authorized-facts outcome)
     :authorized-changes (:authorized-changes outcome) :narrator (:narrator outcome)
     :friction (:friction outcome) :simula-proposals (:simula-proposals outcome)
     :fault-report {:injected-fault fault :attempts attempt :rolled-back? rolled-back?
                    :recovered? true :rollback-state-identical? rollback-identical?
                    :leaked-error-tokens (or (:leaked-error-tokens outcome) #{})}
     :clock (:clock outcome) :turn-one-entailments (:turn-one-entailments outcome)
     :focus-verdict (:focus-verdict outcome) :conditional-verdict (:conditional-verdict outcome)
     :channel-a (:channel-a outcome) :channel-b trace}))

(s/fdef build-exhausted-turn-record
  :args (s/cat :prev-snap ::session-snapshot :outcome ::step-outcome
               :fault ::fault-mode :attempts pos-int? :rollback-identical? boolean?)
  :ret ::turn-record)

(defn- ^:pure build-exhausted-turn-record
  "Assembles a rolled-back turn record when fault retries are exhausted."
  [prev-snap outcome fault attempts rollback-identical?]
  (let [focus (:player/foreground-focus prev-snap)
        next-turn (inc (:turn prev-snap))
        trace {:turn next-turn :phase (:phase prev-snap)
               :epoch-minutes (:epoch-minutes prev-snap) :zone (:zone prev-snap)
               :focus focus :context-fact-count (:context-fact-count prev-snap)
               :injected-fault fault :attempts attempts
               :recovered? false :inflection-halted? false
               :fired-effect-ids #{} :ok? false}]
    {:turn next-turn :prev-state prev-snap :next-state prev-snap
     :projection-facts #{} :authorized-facts #{} :authorized-changes #{}
     :narrator {:narrator-id (:narrator-id prev-snap) :voice-count 1
                :pronouns (:pronouns prev-snap) :emitted-pronouns (:pronouns prev-snap)}
     :friction {:binding-folly-applied? false :risk-action? false :motifs-used [] :motif-cooldown default-motif-cooldown}
     :simula-proposals []
     :fault-report {:injected-fault fault :attempts attempts :rolled-back? true
                    :recovered? false :rollback-state-identical? rollback-identical?
                    :leaked-error-tokens (or (:leaked-error-tokens outcome) #{})}
     :clock {:delta-minutes 0 :inflection-triggered? false :halted-for-inflection? false}
     :turn-one-entailments {:required-axes (:active-axes prev-snap) :satisfied-axes (:entailments prev-snap)}
     :focus-verdict {:active-focus focus :scene-focus focus :hijacked-by-dormant? false :dormant-arcs-activated #{}}
     :conditional-verdict {:zone (:zone prev-snap) :fired-effect-ids #{}
                           :sensory-cues #{} :hierarchy (:locale-hierarchy prev-snap)}
     :channel-a (build-channel-a-prose (:zone prev-snap) focus #{} "The moment pauses without advancing.")
     :channel-b trace}))

(s/fdef execute-with-retries
  :args (s/cat :session ::session :directive ::turn-directive :opts ::step-opts :step-fn fn?)
  :ret ::turn-record)

(defn- ^:pure execute-with-retries
  "Runs a step function with atomic rollback and up to three self-repair retries."
  [session directive opts step-fn]
  (let [prev-snap (session-snapshot session)
        fault-mode (or (:fault-mode directive) :none)]
    (loop [attempt 0
           rolled-back? false
           rollback-identical? true
           last-fault fault-mode]
      (let [attempt-rng (next-prng (+' (:rng-seed session) attempt))
            outcome (step-fn session directive (assoc opts :attempt attempt :rng-seed attempt-rng))]
        (if (= :ok (:status outcome))
          (build-ok-turn-record prev-snap outcome last-fault attempt rolled-back? rollback-identical?)
          (let [fault-seen (or (:fault-type outcome) last-fault :sandbox-error)
                still-identical? (and rollback-identical? (= prev-snap (session-snapshot session)))]
            (if (< attempt max-fault-retries)
              (recur (inc attempt) true still-identical? fault-seen)
              (build-exhausted-turn-record prev-snap outcome fault-seen (inc attempt) still-identical?))))))))

(s/fdef check-inv-1-to-4
  :args (s/cat :record ::turn-record)
  :ret ::failures)

(defn- ^:pure check-inv-1-to-4
  "Audits invariants 1 through 4: projection, permanence, narrator, and friction."
  [{:keys [turn prev-state next-state projection-facts authorized-facts
           authorized-changes narrator friction]}]
  (let [ungrounded (set/difference projection-facts authorized-facts)
        motif-violations (vec (keep (fn [m]
                                      (let [last-t (get (:motif-history prev-state) m)]
                                        (when (and (some? last-t) (< (- turn last-t) (:motif-cooldown friction)))
                                          m)))
                                    (:motifs-used friction)))]
    (cond-> []
      (seq ungrounded)
      (conj {:invariant 1 :reason :inv1/ungrounded-projection :detail {:ungrounded ungrounded}})

      (and (not= (:posture prev-state) (:posture next-state)) (not (contains? authorized-changes :posture)))
      (conj {:invariant 2 :reason :inv2/unauthorized-posture-drift :detail {:prev (:posture prev-state) :next (:posture next-state)}})

      (and (not= (:zone prev-state) (:zone next-state)) (not (contains? authorized-changes :zone)))
      (conj {:invariant 2 :reason :inv2/unauthorized-zone-drift :detail {:prev (:zone prev-state) :next (:zone next-state)}})

      (and (not= (:companions prev-state) (:companions next-state)) (not (contains? authorized-changes :companions)))
      (conj {:invariant 2 :reason :inv2/unauthorized-companion-drift :detail {:prev (:companions prev-state) :next (:companions next-state)}})

      (or (not= 1 (:voice-count narrator))
          (not= (:narrator-id narrator) (:narrator-id next-state))
          (not= (:emitted-pronouns narrator) (:pronouns next-state)))
      (conj {:invariant 3 :reason :inv3/narrator-or-pronoun-drift :detail {:voice-count (:voice-count narrator) :emitted (:emitted-pronouns narrator)}})

      (and (:risk-action? friction) (or (not (:binding-folly-applied? friction)) (<= (:folly-debt next-state) (:folly-debt prev-state))))
      (conj {:invariant 4 :reason :inv4/missing-binding-folly :detail {:prev-debt (:folly-debt prev-state) :next-debt (:folly-debt next-state)}})

      (seq motif-violations)
      (conj {:invariant 4 :reason :inv4/motif-cooldown-violation :detail {:motifs motif-violations :cooldown (:motif-cooldown friction)}}))))

(s/fdef check-inv-5-to-7
  :args (s/cat :record ::turn-record)
  :ret ::failures)

(defn- ^:pure check-inv-5-to-7
  "Audits invariants 5 through 7: Double-Critic gating, context ceiling, and rollback."
  [{:keys [prev-state next-state simula-proposals fault-report channel-a]}]
  (let [unapproved (vec (keep (fn [p]
                                (when (and (:committed? p)
                                           (not (and (:critic-a-approved? p) (:critic-b-approved? p))))
                                  (:node-id p)))
                              simula-proposals))
        approved-ids (into #{}
                           (comp (filter #(and (:committed? %) (:critic-a-approved? %) (:critic-b-approved? %)))
                                 (map :node-id))
                           simula-proposals)
        added-nodes (set/difference (:simula-nodes next-state) (:simula-nodes prev-state))
        untracked (set/difference added-nodes approved-ids)
        prose-leaks (vec (filter #(string/includes? channel-a %) forbidden-prose-tokens))
        fact-count (:context-fact-count next-state)]
    (cond-> []
      (seq unapproved)
      (conj {:invariant 5 :reason :inv5/unapproved-simula-commit :detail {:nodes unapproved}})

      (seq untracked)
      (conj {:invariant 5 :reason :inv5/untracked-simula-node :detail {:nodes untracked}})

      (or (> fact-count context-fact-ceiling)
          (not= fact-count (count (:context-facts next-state))))
      (conj {:invariant 6 :reason :inv6/context-ceiling-exceeded
             :detail {:count fact-count :actual (count (:context-facts next-state)) :ceiling context-fact-ceiling}})

      (or (seq (:leaked-error-tokens fault-report)) (seq prose-leaks))
      (conj {:invariant 7 :reason :inv7/error-leakage
             :detail {:tokens (:leaked-error-tokens fault-report) :prose-leaks prose-leaks}})

      (and (not= :none (:injected-fault fault-report))
           (or (not (:rolled-back? fault-report))
               (not (:rollback-state-identical? fault-report))
               (> (:attempts fault-report) max-fault-retries)
               (not (:recovered? fault-report))))
      (conj {:invariant 7 :reason :inv7/rollback-or-recovery-failure
             :detail {:fault (:injected-fault fault-report) :attempts (:attempts fault-report)
                      :recovered (:recovered? fault-report)}}))))

(s/fdef check-inv-8-to-10
  :args (s/cat :record ::turn-record)
  :ret ::failures)

(defn- ^:pure check-inv-8-to-10
  "Audits invariants 8 through 10: monotonic clock, Turn-1 entailments, and focus loyalty."
  [{:keys [turn prev-state next-state clock turn-one-entailments focus-verdict]}]
  (let [prev-epoch (:epoch-minutes prev-state)
        next-epoch (:epoch-minutes next-state)
        delta (:delta-minutes clock)
        waking? (or (= 1 turn) (= :dream (:phase prev-state)))
        active-focus (:player/foreground-focus next-state)]
    (cond-> []
      (or (neg? delta) (< next-epoch prev-epoch) (not= next-epoch (+' prev-epoch delta)))
      (conj {:invariant 8 :reason :inv8/non-monotonic-epoch
             :detail {:prev prev-epoch :next next-epoch :delta delta}})

      (and (:inflection-triggered? clock) (not (:halted-for-inflection? clock)))
      (conj {:invariant 8 :reason :inv8/missed-inflection-halt :detail {:delta delta}})

      (and waking?
           (or (not= :awake (:phase next-state))
               (not (set/subset? (:required-axes turn-one-entailments) (:satisfied-axes turn-one-entailments)))
               (not (set/subset? (:active-axes next-state) (:entailments next-state)))))
      (conj {:invariant 9 :reason :inv9/turn-one-entailment-gap
             :detail {:required (:required-axes turn-one-entailments)
                      :satisfied (:satisfied-axes turn-one-entailments)
                      :phase (:phase next-state)}})

      (or (not= (:scene-focus focus-verdict) active-focus)
          (not= (:active-focus focus-verdict) active-focus)
          (:hijacked-by-dormant? focus-verdict)
          (seq (:dormant-arcs-activated focus-verdict)))
      (conj {:invariant 10 :reason :inv10/foreground-focus-hijack
             :detail {:active active-focus :scene (:scene-focus focus-verdict)
                      :hijacked (:hijacked-by-dormant? focus-verdict)
                      :activated (:dormant-arcs-activated focus-verdict)}}))))

(s/fdef check-inv-11
  :args (s/cat :record ::turn-record)
  :ret ::failures)

(defn- ^:pure check-inv-11
  "Audits invariant 11: derived locale facet triggers via three-arity isa? and cues."
  [{:keys [next-state conditional-verdict]}]
  (let [expected (compute-fired-effects (:hierarchy conditional-verdict)
                                        (:zone conditional-verdict)
                                        (:conditional-effects next-state))
        exp-ids (:fired-effect-ids expected)
        act-ids (:fired-effect-ids conditional-verdict)
        exp-cues (:sensory-cues expected)
        act-cues (:sensory-cues conditional-verdict)]
    (cond-> []
      (not= (:zone conditional-verdict) (:zone next-state))
      (conj {:invariant 11 :reason :inv11/locale-mismatch
             :detail {:verdict-zone (:zone conditional-verdict) :state-zone (:zone next-state)}})

      (not= exp-ids act-ids)
      (conj {:invariant 11 :reason :inv11/conditional-effect-mismatch
             :detail {:expected exp-ids :actual act-ids}})

      (not (set/subset? exp-cues act-cues))
      (conj {:invariant 11 :reason :inv11/missing-sensory-cue
             :detail {:expected exp-cues :actual act-cues}}))))

(s/fdef build-fuzz-cases
  :args (s/cat :fault-modes ::fault-modes :turn-horizons ::turn-horizons)
  :ret (s/coll-of ::archetype-scenario :kind vector?))

(defn- ^:pure build-fuzz-cases
  "Constructs a bounded stratified matrix covering intents, clock zooms, faults, and horizons."
  [fault-modes turn-horizons]
  (let [f-count (max 1 (count fault-modes))
        h-count (max 1 (count turn-horizons))
        i-count (count canonical-intent-classes)
        z-count (count canonical-clock-zooms)
        intent-zoom-tuples (for [i (range i-count) z (range z-count)]
                             (let [idx (+ (* i z-count) z)]
                               [(nth canonical-intent-classes i)
                                (nth canonical-clock-zooms z)
                                (nth fault-modes (mod idx f-count))
                                (nth turn-horizons (mod idx h-count))]))
        fault-horizon-tuples (for [f (range f-count) h (range h-count)]
                               (let [idx (+ (* f h-count) h)]
                                 [(nth canonical-intent-classes (mod idx i-count))
                                  (nth canonical-clock-zooms (mod idx z-count))
                                  (nth fault-modes f)
                                  (nth turn-horizons h)]))
        unique-tuples (vec (distinct (concat intent-zoom-tuples fault-horizon-tuples)))]
    (vec (map-indexed
          (fn [idx [intent zoom fault horizon]]
            (let [seed-id (keyword "fuzz" (str "c" idx "-" (name intent) "-z" zoom "-h" horizon))]
              {:archetype-id seed-id :seed-id seed-id :world-seed (+' 30000 idx)
               :axis-mask (mod idx 64) :active-axes (mask->axes (mod idx 64))
               :input-mode (nth canonical-input-modes (mod idx 4))
               :initial-focus :focus/fuzz-probe :initial-zone :locale/border-road
               :target-horizon horizon :companions #{} :dormant-arcs #{:arc/dormant-shadow}
               :conditional-effects [{:id :effect/hallowed-blade :trigger-facet :facet/hallowed
                                      :cue-token :cue/silver-resonance :active? true}]
               :scripted-turns [(cond-> {:text (str "Fuzz " (name intent) " at zoom " zoom)
                                         :intent intent :clock-delta zoom :fault-mode fault}
                                  (> horizon 1) (assoc :jump-to-turn horizon))]}))
          unique-tuples))))

(s/fdef build-genesis-matrix
  :args (s/cat)
  :ret ::matrix)

(defn ^:pure build-genesis-matrix
  "Generates the deterministic vector of all 256 genesis test specifications across 64 masks and 4 input modes."
  []
  (vec (for [mask (range 64)
             mode-idx (range (count canonical-input-modes))]
         (genesis-entry mask (nth canonical-input-modes mode-idx) mode-idx))))

(s/fdef archetype-scenarios
  :args (s/cat)
  :ret ::archetypes)

(defn ^:pure archetype-scenarios
  "Returns the ten canonical multi-turn archetype playtest probes."
  []
  (mapv hydrate-archetype canonical-archetype-seeds))

(s/fdef init-session
  :args (s/cat :seed-or-spec ::seed-or-spec)
  :ret ::session)

(defn ^:pure init-session
  "Initializes a pure playtest session from a world seed, genesis spec, archetype scenario, or session map."
  [seed-or-spec]
  (cond
    (and (map? seed-or-spec) (contains? seed-or-spec :event-log) (contains? seed-or-spec :rng-seed))
    seed-or-spec

    (and (integer? seed-or-spec) (not (neg? seed-or-spec)))
    {:seed-id (keyword "seed" (str "w" seed-or-spec)) :world-seed seed-or-spec
     :rng-seed (next-prng seed-or-spec) :turn 0 :phase :dream :axis-mask 0
     :active-axes #{} :input-mode :explicit :epoch-minutes 0 :posture :standing
     :zone :locale/border-road :companions #{} :narrator-id :narrator/aethel-chronicler
     :pronouns :second-person :folly-debt 0 :motif-history {} :simula-nodes #{}
     :context-facts [] :context-fact-count 0 :player/foreground-focus :focus/open-road
     :dormant-arcs #{} :entailments #{} :conditional-effects []
     :locale-hierarchy default-locale-hierarchy :event-log []}

    (and (map? seed-or-spec) (contains? seed-or-spec :world-seed) (contains? seed-or-spec :axis-mask))
    (let [ws (:world-seed seed-or-spec)
          mask (:axis-mask seed-or-spec)]
      (when-not (and (integer? ws) (not (neg? ws)) (integer? mask) (<= 0 mask 63))
        (throw (ex-info "Invalid genesis or archetype seed values"
                        {:type :invalid-seed-spec :world-seed ws :axis-mask mask})))
      {:seed-id (or (:seed-id seed-or-spec) (:archetype-id seed-or-spec) (keyword "seed" (str "w" ws)))
       :world-seed ws :rng-seed (next-prng ws) :turn 0 :phase :dream :axis-mask mask
       :active-axes (or (:active-axes seed-or-spec) (mask->axes mask))
       :input-mode (or (:input-mode seed-or-spec) :explicit)
       :epoch-minutes 0 :posture :standing
       :zone (or (:initial-zone seed-or-spec) :locale/border-road)
       :companions (or (:companions seed-or-spec) #{})
       :narrator-id :narrator/aethel-chronicler :pronouns :second-person
       :folly-debt 0 :motif-history {} :simula-nodes #{}
       :context-facts [] :context-fact-count 0
       :player/foreground-focus (or (:initial-focus seed-or-spec) :focus/open-road)
       :dormant-arcs (or (:dormant-arcs seed-or-spec) #{})
       :entailments #{} :conditional-effects (or (:conditional-effects seed-or-spec) [])
       :locale-hierarchy default-locale-hierarchy :event-log []})

    :else
    (throw (ex-info "Cannot initialize playtest session from supplied seed or spec"
                    {:type :invalid-seed-spec}))))

(s/fdef audit-turn-invariants
  :args (s/cat :turn-record ::turn-record)
  :ret ::audit-result)

(defn ^:pure audit-turn-invariants
  "Evaluates a structured turn record against all eleven playtest invariants without regex."
  [turn-record]
  (when-not (and (map? turn-record)
                 (contains? turn-record :prev-state)
                 (contains? turn-record :next-state)
                 (contains? turn-record :fault-report))
    (throw (ex-info "Malformed turn record supplied to invariant oracle"
                    {:type :invalid-turn-record})))
  (let [failures (vec (concat (check-inv-1-to-4 turn-record)
                              (check-inv-5-to-7 turn-record)
                              (check-inv-8-to-10 turn-record)
                              (check-inv-11 turn-record)))]
    {:ok? (empty? failures)
     :invariants-checked [1 2 3 4 5 6 7 8 9 10 11]
     :failures failures}))

(s/fdef step-playtest-turn
  :args (s/cat :session ::session :player-input ::player-input :opts (s/nilable ::step-opts))
  :ret ::turn-output)

(defn ^:pure step-playtest-turn
  "Executes one pure headless playtest turn, audits all eleven invariants, and appends a replayable log entry."
  [session player-input opts]
  (when-not (and (map? session) (contains? session :event-log) (contains? session :rng-seed))
    (throw (ex-info "Malformed playtest session map" {:type :invalid-session})))
  (let [clean-opts (validate-step-opts opts)
        directive (normalize-turn-input player-input)
        jump-target (:jump-to-turn directive)
        pre-session (if (and (some? jump-target) (> jump-target (inc (:turn session))))
                      (fast-forward-session session jump-target)
                      session)
        step-fn (resolve-step-fn (:phase pre-session) clean-opts)
        record (execute-with-retries pre-session directive clean-opts step-fn)
        audit (audit-turn-invariants record)
        final-trace (assoc (:channel-b record) :ok? (:ok? audit))
        next-snap (:next-state record)
        delta (cond-> {:epoch-delta (:delta-minutes (:clock record))
                       :zone-after (:zone next-snap)
                       :posture-after (:posture next-snap)
                       :added-simula-nodes (set/difference (:simula-nodes next-snap) (:simula-nodes (:prev-state record)))
                       :fired-effect-ids (:fired-effect-ids (:conditional-verdict record))}
                (and (some? jump-target) (> jump-target (inc (:turn session))))
                (assoc :horizon-jump jump-target))
        entry {:turn (:turn next-snap) :input player-input :rng-seed (:rng-seed next-snap)
               :delta delta :trace final-trace}
        next-session (assoc next-snap :event-log (conj (:event-log pre-session) entry))]
    {:session next-session
     :channel-a (:channel-a record)
     :channel-b final-trace
     :audit audit}))

(s/fdef run-scripted-scenario
  :args (s/cat :spec (s/or :archetype ::archetype-scenario :genesis ::genesis-spec)
               :runner fn?)
  :ret ::scenario-run-summary)

(defn- ^:pure run-scripted-scenario
  "Runs all scripted turns of one scenario and collects invariant failures and context peaks."
  [spec runner]
  (loop [session (init-session spec)
         turns (:scripted-turns spec)
         turn-count 0
         max-facts 0
         failures []]
    (if (empty? turns)
      (cond-> {:turns turn-count
               :max-context-facts max-facts}
        (seq failures)
        (assoc :failed-case {:seed-id (:seed-id session)
                             :world-seed (:world-seed session)
                             :event-log (:event-log session)
                             :failures failures}))
      (let [{next-session :session audit :audit} (runner session (first turns) {})
            cur-facts (:context-fact-count next-session)]
        (recur next-session
               (rest turns)
               (inc turn-count)
               (max max-facts cur-facts)
               (into failures (:failures audit)))))))

(s/fdef run-combinatorial-sweep
  :args (s/cat :config (s/nilable ::sweep-config))
  :ret ::sweep-result)

(defn ^:pure run-combinatorial-sweep
  "Executes the genesis matrix, canonical archetypes, and stratified turn-loop fuzz sweep."
  [config]
  (when (and (some? config) (not (map? config)))
    (throw (ex-info "Sweep configuration must be a map or nil" {:type :invalid-sweep-config})))
  (let [cfg (or config {})
        runner (or (:runner-fn cfg) step-playtest-turn)]
    (when-not (fn? runner)
      (throw (ex-info "Sweep :runner-fn must be a function" {:type :invalid-sweep-config})))
    (let [matrix (if (contains? cfg :matrix) (:matrix cfg) (build-genesis-matrix))
          archetypes (if (contains? cfg :archetypes) (:archetypes cfg) (archetype-scenarios))
          fault-modes (if (contains? cfg :fault-modes) (:fault-modes cfg) canonical-fault-modes)
          horizons (if (contains? cfg :turn-horizons) (:turn-horizons cfg) canonical-turn-horizons)
          fuzz-cases (if (and (seq fault-modes) (seq horizons))
                       (build-fuzz-cases fault-modes horizons)
                       [])
          all-specs (vec (concat matrix archetypes fuzz-cases))]
      (reduce (fn [acc spec]
                (let [res (run-scripted-scenario spec runner)
                      fc (:failed-case res)]
                  (cond-> (-> acc
                              (update :total-runs inc)
                              (update :total-turns + (:turns res))
                              (update :max-context-facts max (:max-context-facts res)))
                    (some? fc) (-> (assoc :passed? false)
                                   (update :failed-cases conj fc)))))
              {:passed? true :total-runs 0 :total-turns 0 :failed-cases [] :max-context-facts 0}
              all-specs))))

(s/fdef format-dual-channel
  :args (s/cat :payload ::dual-channel-payload :opts (s/nilable ::format-opts))
  :ret ::non-blank-str)

(defn ^:pure format-dual-channel
  "Formats Channel A story prose and optionally appends the compact Channel B developer trace."
  [{:keys [channel-a channel-b] :as payload} opts]
  (when-not (and (map? payload) (string? channel-a) (not (string/blank? channel-a))
                 (not (has-control-chars? channel-a)) (map? channel-b))
    (throw (ex-info "Invalid dual-channel payload" {:type :invalid-dual-channel})))
  (when (and (some? opts) (not (map? opts)))
    (throw (ex-info "Format options must be a map or nil" {:type :invalid-format-opts})))
  (if (:trace? opts)
    (str channel-a
         "\n[DEV TRACE] "
         "turn=" (:turn channel-b)
         " phase=" (name (:phase channel-b))
         " epoch=" (:epoch-minutes channel-b)
         " zone=" (name (:zone channel-b))
         " focus=" (name (:focus channel-b))
         " facts=" (:context-fact-count channel-b)
         " fault=" (name (:injected-fault channel-b))
         " retries=" (:attempts channel-b)
         " ok=" (:ok? channel-b))
    channel-a))

(s/fdef replay-event-log
  :args (s/cat :initial-seed ::seed-or-spec :event-log ::event-log :step-fn ::replay-step-arg)
  :ret ::replay-result)

(defn ^:pure replay-event-log
  "Replays a captured event log deterministically from an initial seed or spec and checks trace identity."
  [initial-seed event-log step-fn]
  (when-not (vector? event-log)
    (throw (ex-info "Event log must be a vector of event entries" {:type :invalid-event-log})))
  (let [step-opts (cond
                    (nil? step-fn) {}
                    (fn? step-fn) {:step-fn step-fn}
                    (map? step-fn) (validate-step-opts step-fn)
                    :else (throw (ex-info "Replay step-fn must be nil, a function, or step-opts map"
                                          {:type :invalid-replay-step-fn})))]
    (loop [session (init-session initial-seed)
           remaining event-log
           identical? true
           traces []]
      (if (empty? remaining)
        {:identical? identical? :final-state session :traces traces}
        (let [recorded (first remaining)
              {:keys [session channel-b]} (step-playtest-turn session (:input recorded) step-opts)
              replayed (peek (:event-log session))
              match? (and (= (:turn replayed) (:turn recorded))
                          (= (:rng-seed replayed) (:rng-seed recorded))
                          (= (:delta replayed) (:delta recorded))
                          (= (:trace replayed) (:trace recorded)))]
          (recur session
                 (rest remaining)
                 (and identical? match?)
                 (conj traces channel-b)))))))
