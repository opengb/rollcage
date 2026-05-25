(ns circleci.rollcage.test-ring-middleware
  (:require [bond.james :as bond]
            [circleci.rollcage.ring-middleware :as middleware]
            [circleci.rollcage.core :as rollcage]
            [clojure.test :refer (deftest is testing)]
            [speculative.instrument]))

(deftest wrap-rollbar-works
  (let [error (ex-info "something bad happened" {})
        dummy-ring-handler (fn [_]
                             (throw error)
                             {:status 200})
        dummy-request {:uri "/" :params {}}]
    (testing "Reports rollbars when rollcage-client is truthy"
      (let [dummy-rollcage-client {}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client)]
        (bond/with-stub [rollcage/error]
          (let [result (try
                         (wrapped-handler dummy-request)
                         (catch Exception e
                           e))]
            (is (= result error))
            (is (= [[dummy-rollcage-client error {:url "/"}]]
                   (->> rollcage/error
                        bond/calls
                        (map :args))))))))
    (testing "Doesn't report rollbars when rollcage-client is `nil`"
      (let [dummy-rollcage-client nil
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client)]
        (bond/with-stub [rollcage/error]
          (let [result (try
                         (wrapped-handler dummy-request)
                         (catch Exception e
                           e))]
            (is (= result error))
            (is (= 0 (-> rollcage/error bond/calls count)))))))))

(deftest bot-request-detection
  (testing "Detects common bot user agents"
    (is (middleware/bot-request? {:headers {"user-agent" "Googlebot/2.1"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "Mozilla/5.0 (compatible; Googlebot/2.1)"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "Bingbot/2.0"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "AhrefsBot/7.0"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "curl/7.68.0"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "python-requests/2.25.1"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "Slackbot-LinkExpanding 1.0"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "facebookexternalhit/1.1"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "Twitterbot/1.0"}}))
    (is (middleware/bot-request? {:headers {"user-agent" "HeadlessChrome/91.0.4472.124"}})))

  (testing "Does not flag normal browser user agents as bots"
    (is (not (middleware/bot-request? {:headers {"user-agent" "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"}})))
    (is (not (middleware/bot-request? {:headers {"user-agent" "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)"}})))
    (is (not (middleware/bot-request? {:headers {"user-agent" "Mozilla/5.0 (iPhone; CPU iPhone OS 14_0 like Mac OS X)"}}))))

  (testing "Handles missing user-agent gracefully"
    (is (not (middleware/bot-request? {:headers {}})))
    (is (not (middleware/bot-request? {}))))

  (testing "Handles User-Agent header case variations"
    (is (middleware/bot-request? {:headers {"User-Agent" "Googlebot/2.1"}})))

  (testing "Supports custom bot patterns"
    (is (middleware/bot-request? {:headers {"user-agent" "MyCustomBot/1.0"}}
                                 [#"MyCustomBot"]))
    (is (not (middleware/bot-request? {:headers {"user-agent" "Googlebot/2.1"}}
                                      [#"MyCustomBot"])))))

(deftest wrap-rollbar-with-bot-filtering
  (let [error (ex-info "something bad happened" {})
        dummy-ring-handler (fn [_]
                             (throw error)
                             {:status 200})
        bot-request {:uri "/" :params {} :headers {"user-agent" "Googlebot/2.1"}}
        normal-request {:uri "/" :params {} :headers {"user-agent" "Mozilla/5.0 (Windows NT 10.0)"}}]

    (testing "Reports errors for bot requests when ignore-bots? is false (default)"
      (let [dummy-rollcage-client {}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client)]
        (bond/with-stub [rollcage/error]
          (try (wrapped-handler bot-request) (catch Exception _))
          (is (= 1 (-> rollcage/error bond/calls count))))))

    (testing "Does not report errors for bot requests when ignore-bots? is true"
      (let [dummy-rollcage-client {}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client
                                                     {:ignore-bots? true})]
        (bond/with-stub [rollcage/error]
          (try (wrapped-handler bot-request) (catch Exception _))
          (is (= 0 (-> rollcage/error bond/calls count))))))

    (testing "Still reports errors for normal requests when ignore-bots? is true"
      (let [dummy-rollcage-client {}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client
                                                     {:ignore-bots? true})]
        (bond/with-stub [rollcage/error]
          (try (wrapped-handler normal-request) (catch Exception _))
          (is (= 1 (-> rollcage/error bond/calls count))))))

    (testing "Supports custom bot patterns"
      (let [dummy-rollcage-client {}
            custom-bot-request {:uri "/" :params {} :headers {"user-agent" "CustomCrawler/1.0"}}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client
                                                     {:ignore-bots? true
                                                      :bot-patterns [#"CustomCrawler"]})]
        (bond/with-stub [rollcage/error]
          (try (wrapped-handler custom-bot-request) (catch Exception _))
          (is (= 0 (-> rollcage/error bond/calls count))))))

    (testing "Supports custom ignore-request? predicate"
      (let [dummy-rollcage-client {}
            health-check-request {:uri "/health" :params {}}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client
                                                     {:ignore-request? #(= "/health" (:uri %))})]
        (bond/with-stub [rollcage/error]
          (try (wrapped-handler health-check-request) (catch Exception _))
          (is (= 0 (-> rollcage/error bond/calls count))))))

    (testing "Still throws the exception even when ignoring bots"
      (let [dummy-rollcage-client {}
            wrapped-handler (middleware/wrap-rollbar dummy-ring-handler
                                                     dummy-rollcage-client
                                                     {:ignore-bots? true})]
        (is (thrown? Exception (wrapped-handler bot-request)))))))
