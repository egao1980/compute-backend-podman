(in-package #:compute-backend-podman/tests)

;;; 0.3.1: ASSERT-EGRESS-ALLOWED decides through CONFINEMENT-DECIDE (#2).

(defun %old-egress-allowed-p (network host port)
  "0.3.0's own check, kept as the oracle: hosts compared with STRING=."
  (cond ((eq network :allow) t)
        ((compute-protocol:sandbox-network-policy-p network)
         (some (lambda (rule)
                 (and (or (string= (compute-protocol:egress-rule-host rule) host)
                          (string= (compute-protocol:egress-rule-host rule) "*"))
                      (= (compute-protocol:egress-rule-port rule) port)))
               (compute-protocol:sandbox-network-policy-egress network)))
        (t nil)))

(defun %new-egress-allowed-p (network host port)
  (handler-case
      (compute-backend-podman:assert-egress-allowed
       (compute-protocol:make-sandbox-spec :network network) host port)
    (compute-protocol:sandbox-denied () nil)))

(deftest egress-table-old-vs-new
  (let ((differences '()) (cases 0))
    (dolist (network (list :allow :none (%example-policy)))
      (dolist (host '("example.com" "Example.com" "EXAMPLE.COM" "anywhere.test"
                      "other.example" "*" ""))
        (dolist (port '(22 80 443 8443))
          (incf cases)
          (let ((old (and (%old-egress-allowed-p network host port) t))
                (new (and (%new-egress-allowed-p network host port) t))
                (reference (eq :allow (compute-protocol:confinement-decide
                                       (compute-protocol:make-confinement
                                        :network network :deny-read '())
                                       :connect (cons host port)))))
            (ok (eq new reference)
                (format nil "~s ~s:~s agrees with confinement-decide" network host port))
            (unless (eq old new)
              (push (list host port old new) differences))))))
    (ok (= 84 cases))
    ;; The one intended change: hosts compare ignoring case, as in
    ;; confinement-decide (DNS names are case-insensitive).
    (ok (equal '(("EXAMPLE.COM" 443 nil t) ("Example.com" 443 nil t))
               (sort differences #'string< :key #'first))
        (format nil "differences: ~s" differences))))

(deftest egress-host-ignores-case
  (let ((spec (compute-protocol:make-sandbox-spec :network (%example-policy))))
    (ok (compute-backend-podman:assert-egress-allowed spec "Example.COM" 443))
    (ok (signals (compute-backend-podman:assert-egress-allowed spec "Example.COM" 22)
                 'compute-protocol:sandbox-denied))))
