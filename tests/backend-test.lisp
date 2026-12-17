(in-package #:compute-backend-podman/tests)

(defun %has-seq (argv tokens)
  (search tokens argv :test #'equal))

(deftest podman-argv-network-none-and-ro-mounts
  (let* ((spec (compute-protocol:make-sandbox-spec
                :command '("echo" "hi")
                :runtime "alpine:latest"
                :network :none
                :mounts (list #p"/tmp/ws")
                :memory-limit 134217728
                :cpu-limit 1
                :wall-clock 5
                :env '(("FOO" . "bar"))))
         (argv (compute-backend-podman:podman-argv spec)))
    (ok (equal "podman" (first argv)))
    (ok (equal "run" (second argv)))
    (ok (%has-seq argv '("--network" "none")))
    (ok (find "-v" argv :test #'string=))
    (ok (some (lambda (s) (and (stringp s) (search ":ro" s))) argv))
    (ok (some (lambda (s) (and (stringp s) (search "/tmp/ws" s))) argv))
    (ok (%has-seq argv '("--memory" "134217728")))
    (ok (%has-seq argv '("--cpus" "1")))
    (ok (%has-seq argv '("--timeout" "5")))
    (ok (find "alpine:latest" argv :test #'string=))
    (ok (%has-seq argv '("echo" "hi")))))

(deftest podman-argv-network-allow-omits-none
  (let ((argv (compute-backend-podman:podman-argv
               (compute-protocol:make-sandbox-spec
                :command '("true")
                :runtime "alpine"
                :network :allow))))
    (ng (%has-seq argv '("--network" "none")))))

(deftest mount-volume-arg-pairs
  ;; Host side is native (\src on Windows); container side stays POSIX.
  (ok (string= (format nil "~a:/dst:ro" (uiop:native-namestring #p"/src"))
               (compute-backend-podman:mount-volume-arg
                (list #p"/src" #p"/dst"))))
  (ok (string= (format nil "~a:/tmp/ws:ro" (uiop:native-namestring #p"/tmp/ws"))
               (compute-backend-podman:mount-volume-arg #p"/tmp/ws"))))

(defun %example-policy ()
  (compute-protocol:make-sandbox-network-policy
   :egress (list (compute-protocol:make-egress-rule :host "example.com" :port 443)
                 (compute-protocol:make-egress-rule :host "*" :port 80))))

(deftest podman-argv-policy-keeps-none-and-marker
  (let ((argv (compute-backend-podman:podman-argv
               (compute-protocol:make-sandbox-spec
                :command '("true")
                :runtime "alpine"
                :network (%example-policy)))))
    (ok (%has-seq argv '("--network" "none")))
    (ok (%has-seq argv '("--annotation" "compute-protocol.egress-proxy=1")))
    (ok (compute-backend-podman:podman-egress-proxy-needed-p
         (compute-protocol:make-sandbox-spec :network (%example-policy))))
    (ng (compute-backend-podman:podman-egress-proxy-needed-p
         (compute-protocol:make-sandbox-spec :network :none)))
    (ng (compute-backend-podman:podman-egress-proxy-needed-p
         (compute-protocol:make-sandbox-spec :network :allow)))))

;;; #6 (2026-12-17 review): the image is a reference, never a podman option.

(deftest-parametrize image-reference-refused
    ((image)
     :ids ("flag" "flag-eq" "volume" "space" "empty" "newline")
     ("--privileged") ("--network=host") ("-v/:/host") ("alpine id") ("") ((format nil "alpine~%")))
  (ok (signals (compute-backend-podman:podman-argv
                (compute-protocol:make-sandbox-spec :runtime image :command '("alpine" "id")))
               'compute-protocol:compute-error)
      "podman run")
  (ok (signals (compute-backend-podman:podman-open-argv
                (compute-protocol:make-sandbox-spec :runtime image))
               'compute-protocol:compute-error)
      "podman run -d")
  (ok (signals (compute-backend-podman:podman-argv
                (compute-protocol:make-sandbox-spec :command '("true"))
                :default-image image)
               'compute-protocol:compute-error)
      "the default image too"))

(deftest-parametrize image-reference-accepted
    ((image)
     :ids ("name" "tag" "registry" "localhost" "digest")
     ("alpine") ("alpine:3.20") ("docker.io/library/alpine:3.20")
     ("localhost/compute-build:abc12")
     ("alpine@sha256:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"))
  (let ((argv (compute-backend-podman:podman-argv
               (compute-protocol:make-sandbox-spec :runtime image :command '("id")))))
    (ok (%has-seq argv (list "--" image "id")) "-- ends the options before the image")))

(deftest env-nil-value-unsets
  (let* ((spec (compute-protocol:make-sandbox-spec
                :runtime "alpine" :command '("env") :env '(("A" . nil) ("B" . "2"))))
         (run (compute-backend-podman:podman-argv spec))
         (open (compute-backend-podman:podman-open-argv spec))
         (exec (compute-backend-podman:podman-exec-argv "cid" spec)))
    (dolist (argv (list run open exec))
      (ng (find "A=NIL" argv :test #'equal) "no K=NIL")
      (ng (find "A=" argv :test #'equal))
      (ok (%has-seq argv '("-e" "B=2"))))
    (ok (%has-seq run '("--unsetenv" "A")) "run: unset in the container")
    (ok (%has-seq open '("--unsetenv" "A")) "session container: unset")
    (ng (find "--unsetenv" exec :test #'equal) "exec has no --unsetenv: the variable is left out")))

(deftest env-name-refused
  (dolist (name '("" "A=B" "-e"))
    (ok (signals (compute-backend-podman:podman-argv
                  (compute-protocol:make-sandbox-spec :runtime "alpine" :command '("env")
                                                      :env (list (cons name "x"))))
                 'compute-protocol:compute-error)
        (format nil "env name ~s" name))))

(deftest assert-egress-allowed-allow
  (ok (compute-backend-podman:assert-egress-allowed
       (compute-protocol:make-sandbox-spec :network :allow)
       "evil.example" 22)))

(deftest assert-egress-allowed-policy-match
  (let ((spec (compute-protocol:make-sandbox-spec :network (%example-policy))))
    (ok (compute-backend-podman:assert-egress-allowed spec "example.com" 443))
    (ok (compute-backend-podman:assert-egress-allowed spec "anywhere.test" 80))))

(deftest assert-egress-allowed-deny
  (let ((spec (compute-protocol:make-sandbox-spec :network (%example-policy)))
        (none (compute-protocol:make-sandbox-spec :network :none)))
    (ok (signals (compute-backend-podman:assert-egress-allowed spec "example.com" 22)
                 'compute-protocol:sandbox-denied))
    (ok (signals (compute-backend-podman:assert-egress-allowed spec "other.example" 443)
                 'compute-protocol:sandbox-denied))
    (ok (signals (compute-backend-podman:assert-egress-allowed none "example.com" 443)
                 'compute-protocol:sandbox-denied))))
