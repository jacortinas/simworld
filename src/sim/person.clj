(ns sim.person
  "WHOSE IS WHAT OF A PERSON: every key of a pawn, who writes it, and through which function everybody
   else does. One wrong writer, and two systems undo each other on one tick in a thousand.

   The keys of the core stand here. A system says of its own key that it is its own where it plugs
   itself in: (plug/add! :person {:id :torch :what \"...\"}). Whoever needs to change something that is
   not theirs calls the function that is named, in `:through`, or announces what happened
   (sim.events) and leaves it to the owner. Anybody may READ all of it.

   sim.person-test plays a rough day and looks who really writes what."
  (:require
   [clojure.string :as str]
   [sim.plug       :as plug]))

(set! *warn-on-reflection* true)

(plug/add-all! :person
  (concat
   ;; who they are: settled when they are made (sim.pawngen, sim.entity), and theirs from then on
   (for [k [:id :def :kind :name :gender :age :backstory :traits :look :ticker-type :move-ticks :faction :mind]]
     {:id k :by #{} :what "Who they are"})

   [{:id :pos          :by '#{sim.movement sim.job}  :through '[sim.movement/walk-toward sim.movement/glide sim.entity/drop-carried]
     :what "The cell they are on, or are stepping on to. Whoever is carried is where their carrier is"}
    {:id :move         :by '#{sim.movement}          :through '[sim.movement/walk-toward sim.movement/glide]
     :what "The step they are in the middle of. It is always finished"}
    {:id :steps        :by '#{sim.movement}          :through '[sim.movement/walk-toward sim.movement/glide]
     :what "How many they have taken"}

    {:id :job          :by '#{sim.job sim.ai}        :through '[sim.job/assign sim.job/interrupt]
     :what "What they are doing. How far it is, only the job itself writes"}
    {:id :idle-until   :by '#{sim.job sim.ai}        :through '[sim.job/interrupt]
     :what "The tick until which they stand about"}
    {:id :strolled?    :by '#{sim.job sim.ai}        :through '[sim.job/interrupt]
     :what "Whether what they did last was a stroll, after which comes a pause"}
    {:id :carrying     :by '#{sim.entity sim.job}    :through '[sim.entity/pick-up sim.entity/drop-carried sim.job/used-up-delta sim.job/lift-delta]
     :what "The id of what they hold, goods or a friend"}
    {:id :carried-by   :by '#{sim.entity sim.job}    :through '[sim.entity/drop-carried sim.job/lift-delta]
     :what "Who carries them"}
    {:id :own-bed      :by '#{sim.job}
     :what "The bed they last lay down in"}
    {:id :work-priorities :by '#{sim.command}
     :what "What the player wants them to do first"}

    {:id :needs        :by '#{sim.simulation sim.job} :through '[sim.person/refresh]
     :what "How full, rested and amused they are, 0 to 1 each"}
    {:id :spent-since  :by '#{sim.simulation}
     :what "Since when they have had no rest left at all"}
    {:id :disturbed-at :by '#{sim.simulation}
     :what "When footsteps last disturbed their sleep"}

    {:id :health       :by '#{sim.health}            :through '[sim.health/apply-damage sim.health/tend-worst]
     :what "Their wounds"}
    {:id :blood        :by '#{sim.health}            :through '[sim.health/apply-damage]
     :what "How much of it they have left, absent when all"}
    {:id :malnutrition :by '#{sim.health}
     :what "How far gone they are with hunger, absent when not at all"}
    {:id :conditions   :by '#{sim.health}            :through '[sim.health/with-condition]
     :what "What else is wrong with the whole body. Each is its own system's"}

    {:id :skills       :by '#{sim.skill}             :through '[sim.skill/gain-xp sim.skill/fade]
     :what "What they can do, and what they learned today"}
    {:id :thoughts     :by '#{sim.mood}              :through '[sim.mood/add-thought sim.mood/age-thoughts]
     :what "Their memories"}
    {:id :mood         :by '#{sim.simulation}
     :what "How they feel, on its way to what weighs on them now"}
    {:id :mental-state :by '#{sim.mental}
     :what "The breakdown they are in"}
    {:id :calm-left    :by '#{sim.mental}
     :what "For how long they cannot break down again"}
    {:id :low-for      :by '#{sim.mental}
     :what "For how long their mood has been under each line"}]))

(defn refresh
  "`pawn` with so much more of `need`, `by` 0..1, and never more than all of it."
  [pawn need by]
  (assoc-in pawn [:needs need] (min 1.0 (+ (double (get-in pawn [:needs need] 1.0)) (double by)))))

(def ^:private whose
  "() -> {key {:by #{namespace} :through [function]}}. A system owns its key with all that is of it:
   social.talk may write what social.social owns."
  (plug/view :person (fn [entries] (into {} (map (fn [{:keys [id by owner through]}] [id {:by (or by #{owner}) :through (set through)}])) entries))))

(defn functions
  "Every function through which somebody may write what is not theirs."
  []
  (into (sorted-set) (mapcat :through) (vals (whose))))

(defn known? "Does `key` of a person belong to anybody?" [key] (contains? (whose) key))

(defn- of?
  "Is the namespace `ns` the system `owner`, or a part of it? sim.record.death is of sim.record, and in a folder of its own,
   in `builtin` or of a mod, all belong together: social.talk and social.social."
  [owner ns]
  (let [[a b] (map #(str/split (str %) #"\.") [owner ns])]
    (or (= owner ns)
        (if (= "sim" (first a)) (= a (take (count a) b)) (and (next a) (= (first a) (first b)))))))

(defn may-write?
  "May code of the namespace `ns`, which has just called the functions in the set `called`, have written
   `key` of a person?"
  [key ns called]
  (let [{:keys [by through]} (get (whose) key)]
    (boolean (or (some #(of? % ns) by)
                 (some through called)))))
