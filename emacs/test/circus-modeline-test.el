;;; circus-modeline-test.el --- state rules of the Circus block -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'circus-modeline)

(defun circus-modeline-test--state (key data &optional previous-at giraffe)
  (let ((circus-modeline--data data)
        (circus-modeline--previous-at previous-at)
        (circus-modeline--giraffe giraffe))
    (car (circus-modeline--state (assq key circus-modeline-animals)))))

(defun circus-modeline-test--iso (secs-ago)
  (format-time-string "%FT%TZ" (time-subtract nil secs-ago) t))

(ert-deftest circus-modeline-states ()
  (let ((now-ms (* 1000 (float-time))))
    ;; running: JVM counter, a busy seat, or a run ended since the last poll
    (should (eq 'active (circus-modeline-test--state
                         'dog '((animals (dog (in-flight . 1) (recent)))))))
    (should (eq 'active (circus-modeline-test--state
                         'ma '((seats ((id . "馬-1") (status . "invoking")))))))
    (should (eq 'active (circus-modeline-test--state
                         'lu `((animals (lu (in-flight . 0) (last-end-ms . ,now-ms)
                                            (recent (,now-ms t)))))
                         (- (float-time) 10))))
    ;; failed: the latest pair, or the latest turn
    (should (eq 'failed (circus-modeline-test--state
                         'dog `((animals (dog (in-flight . 0) (last-end-ms . 1)
                                              (recent (,(- now-ms 5000) nil))))))))
    (should (eq 'failed (circus-modeline-test--state
                         'hou '((turn (statuses (hou (status . "failed"))))))))
    ;; late: pending past the service level; not late when fresh
    (should (eq 'late (circus-modeline-test--state
                       'xiang `((turn (recorded . ,(circus-modeline-test--iso 1000))
                                      (statuses (xiang (status . "pending"))))))))
    (should (eq 'idle (circus-modeline-test--state
                       'xiang `((turn (recorded . ,(circus-modeline-test--iso 60))
                                      (statuses (xiang (status . "pending"))))))))
    ;; worked: recent runs, a recently active seat, or done on the latest turn
    (should (eq 'worked (circus-modeline-test--state
                         'xiang `((seats ((id . "象-1") (status . "idle")
                                          (last-active . ,(circus-modeline-test--iso 300))))))))
    (should (eq 'worked (circus-modeline-test--state
                         'lu '((turn (statuses (lu (status . "done"))))))))
    ;; 颈 from the reread queue
    (should (eq 'active (circus-modeline-test--state 'giraffe nil nil '(:claimed-at 1 :failed 0))))
    (should (eq 'failed (circus-modeline-test--state 'giraffe nil nil '(:failed 2))))
    (should (eq 'idle (circus-modeline-test--state 'giraffe nil)))))

(ert-deftest circus-modeline-block-order ()
  ;; 蜴 joined on 2027-01-01, once futon3c.circus.serpent existed; its
  ;; activity key must be one the JVM reports.
  (should (eq 'serpent (nth 4 (cl-find "蜴" circus-modeline-animals :key #'cadr :test #'equal))))
  (should (equal (mapconcat #'cadr circus-modeline-animals "") "驴象狗馬猴颈蜴")))

;; The mode line evaluates the block for every window on every redisplay;
;; it is built once per poll and buffer state (claude-3, 2027-01-01).
(ert-deftest circus-modeline-segment-built-once-per-poll ()
  (let ((circus-modeline--data '((seats ((id . "馬-1") (status . "invoking")))))
        (circus-modeline--polled-at 1.0)
        (circus-modeline--error nil)
        (circus-modeline--segment-cache (make-hash-table :test #'equal))
        (circus-modeline--segment-cache-epoch nil)
        (builds 0))
    (cl-letf* ((build (symbol-function 'circus-modeline--segment-1))
               ((symbol-function 'circus-modeline--segment-1)
                (lambda () (setq builds (1+ builds)) (funcall build))))
      (let ((first (circus-modeline--segment)))
        (should (eq first (circus-modeline--segment)))
        (should (= builds 1))
        (with-temp-buffer
          (setq-local session-mode--xiang-off t)
          (circus-modeline--segment)
          (should (= builds 2)))
        (setq circus-modeline--polled-at 2.0)
        (circus-modeline--segment)
        (should (= builds 3))))))

(ert-deftest circus-modeline-parses-each-timestamp-once ()
  "Repeated builds read a seat's timestamp from the cache, not the parser."
  (require 'time-date)
  (let ((circus-modeline--time-cache (make-hash-table :test 'equal))
        (parses 0)
        (at "2027-01-01T17:00:00Z"))
    (cl-letf* ((real (symbol-function 'date-to-time))
               ((symbol-function 'date-to-time)
                (lambda (s) (cl-incf parses) (funcall real s))))
      (dotimes (_ 50) (circus-modeline--seconds at))
      (should (= parses 1))
      (should (= (circus-modeline--seconds at)
                 (float-time (date-to-time at))))
      (should-error (circus-modeline--seconds "not a time")))))

