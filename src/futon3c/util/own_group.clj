(ns futon3c.util.own-group
  "Start long-lived children of the Agency JVM in their own session and
   process group.

   A child started with a plain `ProcessBuilder` inherits the JVM's process
   group, which is futon3c-zone.service's MainPID. So does everything that
   child starts. On 2026-12-06 08:13:27 codex-10 stopped its own job with
   `kill -TERM -- -<pgid>`, a normal way to stop a job and its children; the
   pgid was Agency's, and Agency was down for 17 h. Stopping a child must not
   stop Agency.

   `setsid` (without --fork) runs in place when its caller is not a group
   leader, which a freshly spawned JVM child never is, so the PID that
   `Process` reports is the PID of the real command. Agency stops its children
   by PID and walks descendants by parent PID, never by group, so cleanup is
   unaffected."
  (:require [clojure.java.io :as io]))

(def ^:private setsid-bin
  (delay (some #(when (.canExecute (io/file %)) %)
               ["/usr/bin/setsid" "/bin/setsid"])))

(defn argv
  "Return `command` (a seq of strings) wrapped so it starts in its own
   session. Unchanged when setsid is not installed."
  [command]
  (if-let [bin @setsid-bin]
    (into [bin] command)
    (vec command)))
