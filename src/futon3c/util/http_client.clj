(ns futon3c.util.http-client
  "One HTTP client for the whole JVM, for callers that need only the defaults.

   Each java.net.http.HttpClient owns a selector thread that lives for as long
   as the client is reachable. Creating one per request spent the
   futon3c-zone service's task limit: on 2027-01-02 about 177 such threads were
   alive when it reached 2048 tasks and Agency could not start a thread.

   Put timeouts on the request. Never close the shared client."
  (:import [java.net.http HttpClient]))

(defonce ^:private !shared (delay (HttpClient/newHttpClient)))

(defn shared
  "The shared default client, created on first use."
  ^HttpClient []
  @!shared)
