(ns aethel.play-session-test
  "Unit tests for stateful turn-by-turn interactive CLI (`aethel.play-session`)."
  (:require [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [aethel.llm :as llm]
            [aethel.play-session :as ps]))

(deftest slug-and-cli-parsing-test
  (testing "Pure slug sanitization and CLI flag parsing (zero regex)"
    (is (= "jim-run-1" (ps/safe-session-slug "Jim Run/1")))
    (is (= "session" (ps/safe-session-slug "   ")))
    (is (= {:dir "/tmp/aethel" :cmd "step" :rest ["jim1" "I" "open" "the" "door"]}
           (ps/parse-cli-args ["--dir" "/tmp/aethel" "step" "jim1" "I" "open" "the" "door"] "playtests")))
    (is (= {:dir "playtests" :cmd "new" :rest ["jim1" "42"] :force? true}
           (ps/parse-cli-args ["--force" "new" "jim1" "42"] "playtests")))))

(deftest stateful-turn-by-turn-session-roundtrip-test
  (testing "start-session! and step-session! persist state, isolate Channel A, and log Channel B silently"
    (let [tmp-dir (str (System/getProperty "java.io.tmpdir")
                       "/aethel-play-session-test-" (System/nanoTime))
          calls (atom 0)
          mock-client
          (llm/make-mock-llm
            (fn [req]
              (case (:role req)
                :dream-weaver
                (let [n (swap! calls inc)]
                  (if (= n 1)
                    (pr-str {:extractions []
                             :offered-axes []
                             :declined-axes []
                             :pacing :linger
                             :wake-now false
                             :dream-outcome :pending
                             :scene-label "mist-hung ferry landing"
                             :dream-thread "Warm mist drifts across slick river timber."
                             :prose "Warm mist clings to wet river timber.\n\nA ferry rope hums beside a swaying iron lantern."})
                    (pr-str {:extractions [{:axis :identity :value {:name "Kael"} :confidence :explicit}]
                             :offered-axes [:identity]
                             :declined-axes []
                             :pacing :linger
                             :wake-now false
                             :dream-outcome :pending
                             :scene-label "mist-hung ferry landing"
                             :dream-thread "Kael tested the ferry rope."
                             :prose "You pull the rope taut and hear an oar knock against wood.\n\nA hooded boatman leans over the gunwale, squinting through the steam."})))
                :precommit-critic
                (pr-str {:ok? true :verdict :approve :violations []})
                (pr-str {:ok? true}))))]
      (try
        (let [r0 (ps/start-session! {:dir tmp-dir
                                     :session-name "jim-test"
                                     :seed 777
                                     :llm-client mock-client
                                     :critic-enabled? true})
              r1 (ps/step-session! {:dir tmp-dir
                                    :session-name "jim-test"
                                    :player-input "I pull the humming rope and call out."
                                    :llm-client mock-client
                                    :critic-enabled? true})
              tr (ps/read-player-transcript tmp-dir "jim-test")
              au (ps/read-audit-summary tmp-dir "jim-test")
              md-text (slurp (get-in r0 [:paths :md-path]))]
          (is (true? (:ok? r0)))
          (is (= 0 (:turn r0)))
          (is (string/includes? (:channel-a r0) "Warm mist clings"))
          (is (true? (:ok? r1)))
          (is (= 1 (:turn r1)))
          (is (string/includes? (:channel-a r1) "hooded boatman"))
          (is (= 2 (count (:entries tr))))
          (is (= 1 (get-in au [:summary :turns])))
          (is (= 777 (get-in au [:summary :seed])))
          (is (string/includes? md-text "Channel B — [DEV TRACE]"))
          (is (string/includes? md-text "I pull the humming rope and call out."))
          ;; Overwrite protection: second start-session! without :force? true fails cleanly
          (let [dup-res (ps/start-session! {:dir tmp-dir
                                            :session-name "jim-test"
                                            :seed 888
                                            :llm-client mock-client
                                            :critic-enabled? true})
                force-res (ps/start-session! {:dir tmp-dir
                                              :session-name "jim-test"
                                              :seed 888
                                              :force? true
                                              :llm-client mock-client
                                              :critic-enabled? true})]
            (is (false? (:ok? dup-res)))
            (is (= :session-already-exists (:error dup-res)))
            (is (true? (:ok? force-res)))
            (is (= 888 (:seed force-res)))))
        (finally
          (doseq [f (reverse (file-seq (io/file tmp-dir)))]
            (.delete f)))))))
