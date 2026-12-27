(in-package #:compute-backend-podman/tests)

;;; 0.3.0 argv (egao1980/compute-backend-podman#3) — podman not needed.

(defun %spec (&rest keys) (apply #'compute-protocol:make-sandbox-spec keys))

(deftest mount-volume-arg-modes
  (ok (string= "/src:/dst:rw"
               (compute-backend-podman:mount-volume-arg '("/src" "/dst" :rw))))
  (ok (string= "/src:/dst:ro"
               (compute-backend-podman:mount-volume-arg '("/src" "/dst" :ro))))
  (ok (string= "/src:/dst:ro"
               (compute-backend-podman:mount-volume-arg '("/src" . "/dst"))))
  (ok (signals (compute-backend-podman:mount-volume-arg '("/src" "/dst" :exec))
               'compute-protocol:compute-error)))

(deftest podman-argv-rw-mount-directory-input
  (let ((argv (compute-backend-podman:podman-argv
               (%spec :command '("cat") :runtime "alpine"
                      :mounts '(("/h" "/logs" :rw))
                      :directory "/app" :input "hi"))))
    (ok (equal '("podman" "run" "--rm" "-i") (subseq argv 0 4)))
    (ok (%has-seq argv '("-v" "/h:/logs:rw")))
    (ok (%has-seq argv '("-w" "/app" "--" "alpine" "cat"))))
  (ng (find "-i" (compute-backend-podman:podman-argv (%spec :command '("true")))
            :test #'equal)))

(deftest podman-open-argv-warm-container
  (let ((argv (compute-backend-podman:podman-open-argv
               (%spec :command '("ignored") :runtime "alpine:3.20"
                      :network :none :cpu-limit 2 :memory-limit 1048576
                      :wall-clock 9
                      :mounts '(("/h/logs" "/logs" :rw))
                      :env '(("A" . "1")) :directory "/app")
               :name "compute-x")))
    (ok (equal '("podman" "run" "-d" "--rm" "--name" "compute-x") (subseq argv 0 6)))
    (ok (%has-seq argv '("--network" "none")))
    (ok (%has-seq argv '("--cpus" "2")))
    (ok (%has-seq argv '("--memory" "1048576")))
    (ok (%has-seq argv '("-v" "/h/logs:/logs:rw")))
    (ok (%has-seq argv '("-e" "A=1")))
    (ok (%has-seq argv '("-w" "/app")))
    (ok (equal '("--entrypoint" "sleep" "--" "alpine:3.20" "infinity") (last argv 5)))
    (ng (find "--timeout" argv :test #'equal))
    (ng (find "ignored" argv :test #'equal)))
  (testing "network :allow omits --network none; default image"
    (let ((argv (compute-backend-podman:podman-open-argv
                 (%spec :network :allow) :default-image "debian")))
      (ng (%has-seq argv '("--network" "none")))
      (ok (%has-seq argv '("sleep" "--" "debian" "infinity"))))))

(deftest podman-exec-argv-shape
  (ok (equal '("podman" "exec" "-i" "-w" "/app" "-e" "K=v" "cid" "bash" "-c" "echo hi")
             (compute-backend-podman:podman-exec-argv
              "cid" (%spec :command '("bash" "-c" "echo hi") :input "x"
                           :directory "/app" :env '(("K" . "v"))))))
  (ok (equal '("podman" "exec" "cid" "true")
             (compute-backend-podman:podman-exec-argv "cid" '("true"))))
  (ok (equal '("/opt/podman" "exec" "cid" "true")
             (compute-backend-podman:podman-exec-argv "cid" '("true") :program "/opt/podman")))
  (ok (signals (compute-backend-podman:podman-exec-argv "cid" (%spec))
               'compute-protocol:compute-error)))

(deftest podman-remove-kill-copy-build-argv
  (ok (equal '("podman" "rm" "-f" "-t" "0" "cid")
             (compute-backend-podman:podman-remove-argv "cid")))
  (ok (equal '("podman" "exec" "cid" "sh" "-c")
             (subseq (compute-backend-podman:podman-kill-argv "cid") 0 5)))
  (ok (equal '("podman" "cp" "/h/f" "cid:/app/f")
             (compute-backend-podman:podman-copy-argv "/h/f" "cid:/app/f")))
  (ok (equal '("podman" "build" "-t" "t:1" "-f" "/ctx/Dockerfile.x" "/ctx")
             (compute-backend-podman:podman-build-argv
              "/ctx/" :tag "t:1" :dockerfile "/ctx/Dockerfile.x")))
  (ok (equal '("podman" "build" "/ctx")
             (compute-backend-podman:podman-build-argv "/ctx"))))

(deftest session-class-and-closed-session
  (let ((s (make-instance 'compute-backend-podman:podman-sandbox-session
                          :backend (compute-backend-podman:make-podman-compute-backend)
                          :spec (%spec)
                          :container-id "cid" :name "compute-x")))
    (ok (compute-protocol:sandbox-session-p s))
    (ok (equal "cid" (compute-backend-podman:podman-session-container-id s)))
    (setf (compute-backend-podman:podman-session-closed-p s) t)
    (ok (null (compute-protocol:close-sandbox s)) "close of a closed session is a no-op")
    (ok (signals (compute-protocol:run-sandboxed s '("true"))
                 'compute-protocol:compute-error))
    (ok (signals (compute-backend-podman:podman-copy-to s "/h" "/c")
                 'compute-protocol:compute-error))))

;;; #7: the output cap reaches process-protocol RUN, the cut streams the result.

(defclass recording-process-backend (process-protocol:process-backend)
  ((calls :initform '() :accessor recorded-calls)))

(defmethod process-protocol:backend-run ((b recording-process-backend) command
                                         &rest keys &key &allow-other-keys)
  "Cuts the output of `podman exec` and of any command `yes`."
  (push (cons command keys) (recorded-calls b))
  (if (or (equal "exec" (second command)) (equal "yes" (first (last command))))
      (values 0 "cut" "" '(:output))
      (values 0 "cid" "" nil)))

(deftest output-limit-passed-and-reported
  (let* ((pb (make-instance 'recording-process-backend))
         (b (compute-backend-podman:make-podman-compute-backend :process-backend pb)))
    (testing "one-shot: the spec's limit"
      (compute-protocol:run-sandboxed b (%spec :command '("true") :runtime "alpine"
                                               :output-limit 1234))
      (ok (eql 1234 (getf (rest (first (recorded-calls pb))) :output-limit))))
    (testing "one-shot: the default limit"
      (compute-protocol:run-sandboxed b (%spec :command '("true") :runtime "alpine"))
      (ok (eql compute-protocol:*default-output-limit*
               (getf (rest (first (recorded-calls pb))) :output-limit))))
    (testing "session exec: limit and truncated"
      (compute-protocol:with-sandbox (s b (%spec :runtime "alpine"))
        (let ((r (compute-protocol:run-sandboxed s (%spec :command '("yes") :output-limit 3))))
          (ok (find 3 (recorded-calls pb) :key (lambda (call) (getf (rest call) :output-limit))))
          (ok (equal '(:output) (compute-protocol:sandbox-result-truncated r))))))))

(deftest a-cut-command-is-stopped
  ;; #9: the podman client dies at the cap, its container does not.
  (flet ((commands (function &rest options)
           (let ((pb (make-instance 'recording-process-backend)))
             (funcall function (apply #'compute-backend-podman:make-podman-compute-backend
                                      :process-backend pb options))
             (reverse (mapcar #'first (recorded-calls pb)))))
         (run (where command)
           (compute-protocol:run-sandboxed where (%spec :command (list command) :runtime "alpine"))))
    (testing "one-shot: the named container is removed"
      (destructuring-bind (run remove) (commands (lambda (b) (run b "yes")))
        (let ((name (second (member "--name" run :test #'equal))))
          (ok (stringp name))
          (ok (equal (compute-backend-podman:podman-remove-argv name) remove)))))
    (testing "one-shot: nothing to remove after a run that ended"
      (ok (= 1 (length (commands (lambda (b) (run b "true")))))))
    (flet ((session (b)
             (compute-protocol:with-sandbox (s b (%spec :runtime "alpine"))
               (run s "yes"))))
      (testing "session: its processes are killed"
        (ok (member (compute-backend-podman:podman-kill-argv "cid") (commands #'session)
                    :test #'equal)))
      (testing "session: not with :KILL-ON-TIMEOUT NIL"
        (ng (member (compute-backend-podman:podman-kill-argv "cid")
                    (commands #'session :kill-on-timeout nil)
                    :test #'equal))))))

(deftest missing-podman-is-compute-error
  (let ((b (compute-backend-podman:make-podman-compute-backend
            :program "/nonexistent/podman-for-tests")))
    ;; SBCL fails at spawn (COMPUTE-ERROR); ECL / CCL spawn and exit non-zero.
    (ok (handler-case
            (let ((r (compute-protocol:run-sandboxed
                      b (%spec :command '("true") :runtime "x"))))
              (not (eql 0 (compute-protocol:sandbox-result-exit-code r))))
          (compute-protocol:compute-error () t))
        "a missing podman is a COMPUTE-ERROR or a failed run")
    (ng (compute-backend-podman:podman-available-p b))))
