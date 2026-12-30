;;;; Miser networking backend on MISER-SOCKET.
;;;;
;;;; See LICENSE for licensing information.

(in-package :usocket)

;; Load MISER-SOCKET at compile and load time so standalone compiled bundles
;; work even without evaluating usocket.asd.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-socket"))

(defun handle-condition (condition &optional (socket nil) (host-or-ip nil))
  "Map MISER-SOCKET conditions (including stream I/O socket errors) to
USOCKET conditions."
  (typecase condition
    ((or socket-condition ns-condition) condition)
    (miser-socket:socket-error
     (let ((host (or host-or-ip
                     (and (typep condition 'miser-socket:name-resolution-error)
                          (miser-socket:name-resolution-error-host condition)))))
       (case (miser-socket:socket-error-kind condition)
         ((:interrupted)
          (signal 'interrupted-condition :socket socket))
         ((:address-in-use)
          (error 'address-in-use-error :socket socket))
         ((:address-not-available)
          (error 'address-not-available-error :socket socket))
         ((:already-shutdown)
          (error 'already-shutdown-error :socket socket))
         ((:bad-file-descriptor)
          (error 'bad-file-descriptor-error :socket socket))
         ((:connection-aborted)
          (error 'connection-aborted-error :socket socket))
         ((:connection-refused)
          (error 'connection-refused-error :socket socket))
         ((:connection-reset)
          (error 'connection-reset-error :socket socket))
         ((:host-down)
          (error 'host-down-error :socket socket))
         ((:host-unreachable)
          (error 'host-unreachable-error :socket socket))
         ((:invalid-address :invalid-argument)
          (error 'invalid-argument-error :socket socket))
         ((:network-down)
          (error 'network-down-error :socket socket))
         ((:network-reset)
          (error 'network-reset-error :socket socket))
         ((:network-unreachable)
          (error 'network-unreachable-error :socket socket))
         ((:no-buffers)
          (error 'no-buffers-error :socket socket))
         ((:not-connected)
          (error 'shutdown-error :socket socket))
         ((:operation-not-permitted)
          (error 'operation-not-permitted-error :socket socket))
         ((:operation-not-supported)
          (error 'operation-not-supported-error :socket socket))
         ((:out-of-memory)
          (error 'out-of-memory-error :socket socket))
         ((:protocol-not-supported)
          (error 'protocol-not-supported-error :socket socket))
         ((:timeout)
          (error 'timeout-error :socket socket))
         ((:socket-type-not-supported)
          (error 'socket-type-not-supported-error :socket socket))
         ((:host-not-found)
          (error 'ns-host-not-found-error :socket socket :host-or-ip host))
         ((:try-again)
          (error 'ns-try-again-error :socket socket :host-or-ip host))
         ((:no-recovery)
          (error 'ns-no-recovery-error :socket socket :host-or-ip host))
         (otherwise
          (typecase condition
            (miser-socket:name-resolution-error
             (error 'ns-unknown-error
                    :socket socket
                    :host-or-ip host
                    :real-error condition))
            (t
             (error 'unknown-error
                    :socket socket
                    :real-error condition
                    :errno (or (miser-socket:socket-error-code condition) 0))))))))))

(defun %miser-resolve-candidates (host)
  "Resolve a USOCKET host specification to an ordered list of candidate IP byte
vectors, preferring IPv4 unless *IPV6-ONLY-P* is true while retaining IPv6
fallback addresses."
  (cond ((null host) nil)
        (t
         (let* ((hosts (get-hosts-by-name (host-to-hostname host)))
                (ipv4 (remove-if-not (lambda (ip) (= (length ip) 4)) hosts))
                (ipv6 (remove-if (lambda (ip) (= (length ip) 4)) hosts))
                (ordered (cond (*ipv6-only-p* ipv6)
                               (t (append ipv4 ipv6)))))
           (unless ordered
             (error 'ns-host-not-found-error :host-or-ip host))
           ordered))))

(defun %miser-resolve-host (host)
  "Resolve a USOCKET host specification to a single IP byte vector."
  (first (%miser-resolve-candidates host)))

(defun %miser-pair-candidates (remotes locals host)
  (cond ((null locals) (mapcar (lambda (r) (cons r nil)) remotes))
        (t
         (let ((pairs '()))
           (dolist (remote remotes)
             (let ((local (find (length remote) locals :key #'length)))
               (when local
                 (push (cons remote local) pairs))))
           (unless pairs
             (error 'ns-host-not-found-error :host-or-ip host))
           (nreverse pairs)))))

(defun %miser-connect-tcp (host port conn-timeout read-timeout
                           nodelay-specified nodelay local-host local-port element-type)
  "Connect TCP trying candidate addresses in IPv4-first (or IPv6-only) order
while honoring a shared connect timeout deadline."
  (let* ((remotes (%miser-resolve-candidates host))
         (locals (%miser-resolve-candidates local-host))
         (pairs (%miser-pair-candidates remotes locals host))
         (deadline (and conn-timeout (> conn-timeout 0)
                        (+ (get-internal-real-time)
                           (round (* conn-timeout internal-time-units-per-second)))))
         (last-error nil))
    (do ((tail pairs (cdr tail)))
        ((null tail))
      (let* ((pair (car tail))
             (remaining-count (length tail))
             (remote (car pair))
             (local (cdr pair))
             (rem (cond ((null conn-timeout) nil)
                        ((= conn-timeout 0) 0)
                        (t
                         (let ((left (max 0 (- deadline (get-internal-real-time)))))
                           (/ (cond ((= remaining-count 1) left)
                                    (t (max 1 (floor left remaining-count))))
                              internal-time-units-per-second))))))
        (handler-case
            (return-from %miser-connect-tcp
              (apply #'miser-socket:tcp-connect
                     remote port
                     :timeout rem
                     :receive-timeout read-timeout
                     :local-host local
                     :local-port local-port
                     :element-type element-type
                     (when nodelay-specified
                       (list :nodelay nodelay))))
          (miser-socket:socket-error (c)
            (setq last-error c)
            (when (and conn-timeout
                       (or (= conn-timeout 0)
                           (and deadline (>= (get-internal-real-time) deadline))))
              (error c))))))
    (error last-error)))

(defun socket-connect-internal (host &key port (protocol :stream)
                                       (element-type 'character)
                                       timeout
                                       (connection-timeout nil conn-timeout-p)
                                       (read-timeout nil read-timeout-p)
                                       deadline
                                       (nodelay nil nodelay-specified)
                                       local-host local-port)
  (when deadline
    (unsupported 'deadline 'socket-connect))
  (let ((conn-timeout* (if conn-timeout-p connection-timeout timeout))
        (read-timeout* (if read-timeout-p read-timeout timeout))
        (nodelay* (if (eq nodelay :if-supported) t nodelay)))
    (with-mapped-conditions (nil host)
      (ecase protocol
        (:stream
         (let ((sock (%miser-connect-tcp host port conn-timeout* read-timeout*
                                         nodelay-specified nodelay*
                                         local-host local-port element-type)))
           (make-stream-socket :socket sock
                               :stream (miser-socket:socket-stream sock))))
        (:datagram
         (let* ((remotes (%miser-resolve-candidates host))
                (locals (%miser-resolve-candidates local-host))
                (pair (cond ((and remotes locals)
                             (first (%miser-pair-candidates remotes locals host)))
                            (remotes (cons (first remotes) nil))
                            (locals (cons nil (first locals)))
                            (t (cons nil nil))))
                (remote (car pair))
                (local (cdr pair))
                (family (cond (remote (miser-socket:address-family remote))
                              (local (miser-socket:address-family local))
                              (*ipv6-only-p* ':ipv6)
                              (t ':ipv4)))
                (sock (miser-socket:udp-open :host remote
                                             :port port
                                             :local-host local
                                             :local-port local-port
                                             :receive-timeout read-timeout*
                                             :family family)))
           (make-datagram-socket sock :connected-p (and remote port t))))))))

(defun %miser-listen-wildcard (port backlog reuse)
  "Bind a dual-stack IPv6 wildcard listener (IPV6_V6ONLY = NIL), falling back
to IPv4 wildcard when IPv6 or dual-stack binding is unavailable (e.g., OpenBSD)."
  (handler-case
      (miser-socket:tcp-listen "::" port
                               :backlog backlog
                               :reuse-address reuse
                               :ipv6-only nil)
    (miser-socket:socket-error (c)
      (unless (member (miser-socket:socket-error-kind c)
                      '(:socket-type-not-supported :protocol-not-supported
                        :operation-not-supported :invalid-argument
                        :address-not-available))
        (error c))
      (miser-socket:tcp-listen "0.0.0.0" port
                               :backlog backlog
                               :reuse-address reuse))))

(defun socket-listen-internal (host &key port reuseaddress
                                      (reuse-address nil reuse-address-supplied-p)
                                      (backlog 5)
                                      (element-type 'character))
  (let ((reuse (if reuse-address-supplied-p reuse-address reuseaddress))
        (listen-port (or port *auto-port*)))
    (with-mapped-conditions (nil host)
      (let* ((wildcard-p (or (null host) (equalp host *wildcard-host*)))
             (sock (cond ((and wildcard-p *ipv6-only-p*)
                          (miser-socket:tcp-listen "::" listen-port
                                                   :backlog backlog
                                                   :reuse-address reuse
                                                   :ipv6-only t))
                         (wildcard-p
                          (%miser-listen-wildcard listen-port backlog reuse))
                         (*ipv6-only-p*
                          (miser-socket:tcp-listen (%miser-resolve-host host) listen-port
                                                   :backlog backlog
                                                   :reuse-address reuse
                                                   :ipv6-only t))
                         (t
                          (miser-socket:tcp-listen (%miser-resolve-host host) listen-port
                                                   :backlog backlog
                                                   :reuse-address reuse)))))
        (make-stream-server-socket sock :element-type element-type)))))

(defmethod socket-accept ((usocket stream-server-usocket) &key element-type)
  (with-mapped-conditions (usocket)
    (let ((sock (miser-socket:tcp-accept (socket usocket)
                                         :element-type (or element-type
                                                           (element-type usocket)))))
      (make-stream-socket :socket sock
                          :stream (miser-socket:socket-stream sock)))))

(defmethod socket-close ((usocket usocket))
  (with-mapped-conditions (usocket)
    (when (and (stream-usocket-p usocket)
               (open-stream-p (socket-stream usocket)))
      (ignore-errors (finish-output (socket-stream usocket))))
    (miser-socket:socket-close (socket usocket) :abort t)))

(defmethod socket-shutdown ((usocket usocket) direction)
  (with-mapped-conditions (usocket)
    (miser-socket:socket-shutdown (socket usocket) direction)))

(defmethod get-local-name ((usocket usocket))
  (with-mapped-conditions (usocket)
    (miser-socket:socket-local-address (socket usocket))))

(defmethod get-peer-name ((usocket usocket))
  (with-mapped-conditions (usocket)
    (miser-socket:socket-peer-address (socket usocket))))

(defmethod get-local-address ((usocket usocket))
  (nth-value 0 (get-local-name usocket)))

(defmethod get-peer-address ((usocket usocket))
  (nth-value 0 (get-peer-name usocket)))

(defmethod get-local-port ((usocket usocket))
  (nth-value 1 (get-local-name usocket)))

(defmethod get-peer-port ((usocket usocket))
  (nth-value 1 (get-peer-name usocket)))

(defun get-hosts-by-name (name)
  (with-mapped-conditions (nil name)
    (miser-socket:resolve-host name)))

(defun get-host-by-address (address)
  (with-mapped-conditions (nil address)
    (miser-socket:reverse-lookup address)))

(defun get-host-name ()
  (miser-socket:host-name))

(defmethod socket-send ((usocket datagram-usocket) buffer size &key host port (offset 0))
  (with-mapped-conditions (usocket host)
    (let* ((sock (socket usocket))
           (remote (when host
                     (first (miser-socket:resolve-host (host-to-hostname host)
                                                       :family (miser-socket:socket-family sock)))))
           (count (or size (- (length buffer) offset))))
      (miser-socket:socket-send sock
                                buffer
                                :start offset
                                :end (+ offset count)
                                :host remote
                                :port port))))

(defmethod socket-receive ((usocket datagram-usocket) buffer length
                           &key (element-type '(unsigned-byte 8)))
  (with-mapped-conditions (usocket)
    (let* ((buf (or buffer
                    (make-array (or length +max-datagram-packet-size+)
                                :element-type element-type)))
           (end (if length (min length (length buf)) (length buf))))
      (multiple-value-bind (count rhost rport)
          (miser-socket:socket-receive (socket usocket) buf :end end)
        (values buf count rhost rport)))))

;;; Wait-list

(defun %setup-wait-list (wait-list)
  (declare (ignore wait-list)))

(defun %add-waiter (wait-list waiter)
  (declare (ignore wait-list waiter)))

(defun %remove-waiter (wait-list waiter)
  (declare (ignore wait-list waiter)))

(defun wait-for-input-internal (wait-list &key timeout)
  (with-mapped-conditions ()
    (let* ((waiters (wait-list-waiters wait-list))
           (ready (miser-socket:wait-for-input (mapcar #'socket waiters)
                                               :timeout timeout)))
      (dolist (w waiters)
        (when (member (socket w) ready)
          (setf (state w) :read)))))
  wait-list)
