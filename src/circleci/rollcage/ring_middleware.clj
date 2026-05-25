(ns circleci.rollcage.ring-middleware
  (:require [circleci.rollcage.core :as rollcage]
            [clojure.string :as string]))

(def ^:private default-bot-patterns
  "Common bot/crawler User-Agent patterns"
  [#"(?i)bot\b"
   #"(?i)crawler"
   #"(?i)spider"
   #"(?i)slurp"
   #"(?i)mediapartners"
   #"(?i)wget"
   #"(?i)curl/"
   #"(?i)python-requests"
   #"(?i)libwww"
   #"(?i)httpunit"
   #"(?i)nutch"
   #"(?i)phpcrawl"
   #"(?i)biglotron"
   #"(?i)gigabot"
   #"(?i)webalta"
   #"(?i)ia_archiver"
   #"(?i)facebookexternalhit"
   #"(?i)twitterbot"
   #"(?i)linkedinbot"
   #"(?i)embedly"
   #"(?i)quora link preview"
   #"(?i)showyoubot"
   #"(?i)outbrain"
   #"(?i)pinterest"
   #"(?i)slackbot"
   #"(?i)vkshare"
   #"(?i)w3c_validator"
   #"(?i)redditbot"
   #"(?i)applebot"
   #"(?i)whatsapp"
   #"(?i)flipboard"
   #"(?i)tumblr"
   #"(?i)bitlybot"
   #"(?i)skypeuripreview"
   #"(?i)nuzzel"
   #"(?i)discordbot"
   #"(?i)qwantify"
   #"(?i)pinterestbot"
   #"(?i)bitrix"
   #"(?i)xing-contenttabreceiver"
   #"(?i)chrome-lighthouse"
   #"(?i)telegrambot"
   #"(?i)ahrefsbot"
   #"(?i)semrushbot"
   #"(?i)mj12bot"
   #"(?i)dotbot"
   #"(?i)petalbot"
   #"(?i)baiduspider"
   #"(?i)yandex"
   #"(?i)duckduckbot"
   #"(?i)sogou"
   #"(?i)exabot"
   #"(?i)facebot"
   #"(?i)uptimerobot"
   #"(?i)pingdom"
   #"(?i)statuscake"
   #"(?i)headlesschrome"])

(defn bot-request?
  "Returns true if the request appears to be from a bot/crawler based on User-Agent.
  Accepts an optional second argument for custom bot patterns (regex sequences)."
  ([req]
   (bot-request? req default-bot-patterns))
  ([req bot-patterns]
   (when-let [user-agent (or (get-in req [:headers "user-agent"])
                             (get-in req [:headers "User-Agent"]))]
     (boolean (some #(re-find % user-agent) bot-patterns)))))

(defn wrap-rollbar
  "Ring middleware that reports exceptions to Rollbar.

  Options map (optional third argument):
  - :ignore-bots?    - When true, skip reporting for bot/crawler requests (default: false)
  - :bot-patterns    - Custom regex patterns for bot detection (default: built-in patterns)
  - :ignore-request? - Custom predicate (fn [request]) to skip reporting for specific requests"
  ([handler rollcage-client]
   (wrap-rollbar handler rollcage-client {}))
  ([handler rollcage-client {:keys [ignore-bots? bot-patterns ignore-request?]}]
   (if-not rollcage-client
     handler
     (fn [req]
       (try
         (handler req)
         (catch Exception e
           (let [is-bot? (and ignore-bots?
                              (bot-request? req (or bot-patterns default-bot-patterns)))
                 should-ignore? (and ignore-request? (ignore-request? req))]
             (when-not (or is-bot? should-ignore?)
               (rollcage/error rollcage-client e {:url (:uri req)})))
           (throw e)))))))
