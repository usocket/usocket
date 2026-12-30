;;;; EGCL networking backend on EGCL-SOCKETS.
;;;;
;;;; See LICENSE for licensing information.

(in-package :usocket)

(defun handle-condition (condition &optional (socket nil) (host-or-ip nil))
  "Map EGCL-SOCKETS conditions to USOCKET conditions."
  (typecase condition
    ((or socket-condition ns-condition) condition)
    (egcl-sockets:io-timeout
     (error 'timeout-error :socket socket))
    (egcl-sockets:socket-os-error
     (case (egcl-sockets:socket-os-error-kind condition)
       (:interrupted
        (signal 'interrupted-condition :socket socket))
       (:address-in-use
        (error 'address-in-use-error :socket socket))
       (:address-not-available
        (error 'address-not-available-error :socket socket))
       (:already-shutdown
        (error 'already-shutdown-error :socket socket))
       (:bad-file-descriptor
        (error 'bad-file-descriptor-error :socket socket))
       (:connection-aborted
        (error 'connection-aborted-error :socket socket))
       (:connection-refused
        (error 'connection-refused-error :socket socket))
       (:connection-reset
        (error 'connection-reset-error :socket socket))
       (:host-down
        (error 'host-down-error :socket socket))
       (:host-unreachable
        (error 'host-unreachable-error :socket socket))
       (:invalid-argument
        (error 'invalid-argument-error :socket socket))
       (:network-down
        (error 'network-down-error :socket socket))
       (:network-reset
        (error 'network-reset-error :socket socket))
       (:network-unreachable
        (error 'network-unreachable-error :socket socket))
       (:no-buffers
        (error 'no-buffers-error :socket socket))
       (:not-connected
        (error 'shutdown-error :socket socket))
       (:operation-not-permitted
        (error 'operation-not-permitted-error :socket socket))
       (:operation-not-supported
        (error 'operation-not-supported-error :socket socket))
       (:out-of-memory
        (error 'out-of-memory-error :socket socket))
       (:protocol-not-supported
        (error 'protocol-not-supported-error :socket socket))
       (:socket-type-not-supported
        (error 'socket-type-not-supported-error :socket socket))
       (:timeout
        (error 'timeout-error :socket socket))
       (:host-not-found
        (error 'ns-host-not-found-error :socket socket :host-or-ip host-or-ip))
       (:try-again
        (error 'ns-try-again-error :socket socket :host-or-ip host-or-ip))
       (:no-recovery
        (error 'ns-no-recovery-error :socket socket :host-or-ip host-or-ip))
       (otherwise
        (error 'unknown-error
               :socket socket
               :real-error condition
               :errno (or (egcl-sockets:socket-os-error-errno condition) 0)))))))

(defun socket-connect-internal (host &key port (protocol :stream)
                                       (element-type 'character)
                                       timeout
                                       (connection-timeout nil conn-timeout-p)
                                       (read-timeout nil read-timeout-p)
                                       deadline
                                       (nodelay t)
                                       local-host local-port)
  (when deadline
    (unsupported 'deadline 'socket-connect))
  (let ((conn-timeout* (if conn-timeout-p connection-timeout timeout))
        (read-timeout* (if read-timeout-p read-timeout timeout)))
    (with-mapped-conditions (nil host)
      (ecase protocol
        (:stream
         (when (or local-host local-port)
           (unsupported 'local-host 'socket-connect))
         (let ((stream (egcl-sockets:socket-connect
                        (host-to-hostname host) port
                        :timeout conn-timeout*
                        :element-type element-type
                        :nodelay (and nodelay t))))
           (when read-timeout*
             (setf (egcl-sockets:socket-option stream :receive-timeout)
                   read-timeout*))
           (make-stream-socket :socket stream :stream stream)))
        (:datagram
         (let ((socket (egcl-sockets:udp-open
                        :host (and host (host-to-hostname host))
                        :port port
                        :local-host (and local-host (host-to-hostname local-host))
                        :local-port local-port)))
           (when read-timeout*
             (setf (egcl-sockets:socket-option socket :receive-timeout)
                   read-timeout*))
           (make-datagram-socket socket :connected-p (and host port t))))))))

(defun %egcl-listen-wildcard (port backlog reuse)
  "Listen on the dual-stack IPv6 wildcard, or on the IPv4 wildcard where
IPv6 is not available."
  (handler-case
      (egcl-sockets:socket-listen "::" port
                                  :backlog backlog
                                  :reuse-address reuse
                                  :ipv6-only nil)
    (egcl-sockets:socket-os-error (c)
      (unless (member (egcl-sockets:socket-os-error-kind c)
                      '(:socket-type-not-supported :protocol-not-supported
                        :address-not-available :invalid-argument))
        (error c))
      (egcl-sockets:socket-listen "0.0.0.0" port
                                  :backlog backlog
                                  :reuse-address reuse))))

(defun socket-listen-internal (host &key port reuseaddress
                                      (reuse-address nil reuse-address-supplied-p)
                                      (backlog 5)
                                      (element-type 'character))
  (let ((reuse (if reuse-address-supplied-p reuse-address reuseaddress))
        (port (or port *auto-port*)))
    (with-mapped-conditions (nil host)
      (let ((listener
              (if (or (null host) (equalp host *wildcard-host*))
                  (if *ipv6-only-p*
                      (egcl-sockets:socket-listen "::" port
                                                  :backlog backlog
                                                  :reuse-address reuse
                                                  :ipv6-only t)
                      (%egcl-listen-wildcard port backlog reuse))
                  (egcl-sockets:socket-listen (host-to-hostname host) port
                                              :backlog backlog
                                              :reuse-address reuse
                                              :ipv6-only *ipv6-only-p*))))
        (make-stream-server-socket listener :element-type element-type)))))

(defmethod socket-accept ((usocket stream-server-usocket) &key element-type)
  (with-mapped-conditions (usocket)
    (let ((stream (egcl-sockets:socket-accept
                   (socket usocket)
                   :element-type (or element-type (element-type usocket)))))
      (make-stream-socket :socket stream :stream stream))))

(defmethod socket-close ((usocket usocket))
  (with-mapped-conditions (usocket)
    (egcl-sockets:socket-close (socket usocket))))

(defmethod socket-shutdown ((usocket usocket) direction)
  (declare (ignore direction))
  (unsupported 'shutdown 'socket-shutdown))

(defmethod get-local-name ((usocket usocket))
  (with-mapped-conditions (usocket)
    (egcl-sockets:socket-local-name (socket usocket))))

(defmethod get-peer-name ((usocket usocket))
  (with-mapped-conditions (usocket)
    (egcl-sockets:socket-peer-name (socket usocket))))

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
    (egcl-sockets:resolve-host name)))

(defun get-host-by-address (address)
  (with-mapped-conditions (nil address)
    (egcl-sockets:reverse-lookup address)))

(defun get-host-name ()
  (machine-instance))

(defmethod socket-send ((usocket datagram-usocket) buffer size &key host port (offset 0))
  (with-mapped-conditions (usocket host)
    (egcl-sockets:udp-send (socket usocket) buffer
                           :start offset
                           :end (+ offset (or size (- (length buffer) offset)))
                           :host (and host (host-to-hostname host))
                           :port port)))

(defmethod socket-receive ((usocket datagram-usocket) buffer length
                           &key (element-type '(unsigned-byte 8)))
  (with-mapped-conditions (usocket)
    (let* ((buffer (or buffer
                       (make-array (or length +max-datagram-packet-size+)
                                   :element-type element-type)))
           (end (if length (min length (length buffer)) (length buffer))))
      (multiple-value-bind (count host port)
          (egcl-sockets:udp-receive (socket usocket) buffer :end end)
        (values buffer count host port)))))

;;; Wait-list
;;;
;;; EGCL-SOCKETS waits on one socket at a time, with a timeout in
;;; milliseconds where zero polls and a negative value waits
;;; indefinitely.  A single waiter gets the whole timeout in one call;
;;; several are polled in turn in short slices until one is ready or the
;;; timeout passes.

(defconstant +egcl-wait-slice-ms+ 20)

(defun %setup-wait-list (wait-list)
  (declare (ignore wait-list)))

(defun %add-waiter (wait-list waiter)
  (declare (ignore wait-list waiter)))

(defun %remove-waiter (wait-list waiter)
  (declare (ignore wait-list waiter)))

(defun %egcl-ready-p (waiter milliseconds)
  (let ((socket (socket waiter)))
    (etypecase waiter
      (stream-usocket
       (egcl-sockets:%socket-wait-for-input socket milliseconds))
      (stream-server-usocket
       (egcl-sockets:%socket-listener-ready-p socket milliseconds))
      (datagram-usocket
       (egcl-sockets:%socket-listener-ready-p
        (egcl-sockets:datagram-socket-handle socket) milliseconds)))))

(defun wait-for-input-internal (wait-list &key timeout)
  (with-mapped-conditions ()
    (let ((waiters (wait-list-waiters wait-list)))
      (if (null (rest waiters))
          (let ((waiter (first waiters)))
            (when (and waiter
                       (%egcl-ready-p waiter (if timeout (ceiling (* timeout 1000)) -1)))
              (setf (state waiter) :read)))
          (let ((deadline (and timeout
                               (+ (get-internal-real-time)
                                  (* timeout internal-time-units-per-second))))
                (slice (if (and timeout (zerop timeout)) 0 +egcl-wait-slice-ms+)))
            (loop
              (let ((ready nil))
                (dolist (waiter waiters)
                  (when (%egcl-ready-p waiter slice)
                    (setf (state waiter) :read
                          ready t)))
                (when (or ready
                          (and deadline (>= (get-internal-real-time) deadline)))
                  (return))))))))
  wait-list)
