(in-package :psos)

;;; PSOS condition/restart macros -- calling conventions:
;;; - BINDINGS is a list of (designator handler-form); handler forms are
;;;   evaluated once, in order, when the binding form is entered.
;;; - BODY runs with the new bindings installed; expansion uses a single
;;;   LET* (sequential, no redundant nesting) plus the required SPECIALs.
;;; - Gensyms come from WITH-PS-GENSYMS; user code is never evaluated twice.

(defpsmacro handler-bind (bindings &body body)
  ;; Evaluate BODY with HANDLER added for each (TYPE HANDLER) in BINDINGS.
  (with-ps-gensyms (local-handlers)
    `(let* ((,local-handlers (list ,@(mapcar #'(lambda (binding)
                                                 (destructuring-bind (type handler)
                                                     binding
                                                   `(create 'type ,type
                                                            'fn ,handler)))
                                             bindings)))
            (*original-handlers* *active-handlers*)
            (*active-handlers* (append ,local-handlers *original-handlers*)))
       (declare (special *original-handlers* *active-handlers*))
       ,@body)))

(defpsmacro restart-bind (bindings &body body)
  ;; Evaluate BODY with HANDLER installed for each (NAME HANDLER) in BINDINGS.
  (with-ps-gensyms (local-restarts)
    `(let* ((,local-restarts (list ,@(mapcar #'(lambda (binding)
                                                 (destructuring-bind (name handler)
                                                     binding
                                                   `(create 'name ',name
                                                            'fn ,handler)))
                                             bindings)))
            (*active-restarts* (append ,local-restarts *active-restarts*)))
       (declare (special *active-restarts*))
       ,@body)))

(defpsmacro restart-case (form &rest clauses)
  ;; Evaluate FORM with restarts CLAUSES = (NAME LAMBDA-LIST . BODY) installed.
  ;; Each restart exits non-locally via THROW and runs its body with the
  ;; arguments passed to INVOKE-RESTART.
  ;; FIXME: tag should be generated per-run, not lexically.
  ;; Recursively called functions with the same restarts will
  ;; improperly catch as it is now when INVOKE-RESTART is used
  ;; to pluck out a restart that is deeper in the stack.  fix is not
  ;; urgent but this is clearly a bug
  (with-ps-gensyms (args-to-restart local-restarts tag)
    `(let ((,local-restarts
            (list ,@(mapcar #'(lambda (clause)
                                (destructuring-bind (name lambda-list &body body)
                                    clause
                                  ;; todo strip out :report, :interactive, :test
                                  `(create 'name ',name
                                           'fn (lambda ()
                                                 (let ((,args-to-restart arguments))
                                                   (throw (create 'ps-signal-p t
                                                                  'ps-signal-tag ',tag
                                                                  'continuation (lambda ()
                                                                                  (apply (lambda ,lambda-list
                                                                                           ,@body)
                                                                                         ,args-to-restart)))))))))
                            clauses))))

       (ps:try (let ((*active-restarts* (append ,local-restarts *active-restarts*)))
                 (declare (special *active-restarts*))
                 ,form)
               (:catch (err)
                 (if (and err (getprop err 'ps-signal-p) (eql ',tag (getprop err 'ps-signal-tag)))
                     (funcall (getprop err 'continuation))
                     (throw err)))))))

(defpsmacro unwind-protect (protected &body cleanup)
  ;; Evaluate PROTECTED, always running CLEANUP afterwards.
  `(try ,protected
        (:finally ,@cleanup)))

(defpsmacro handler-case (form &rest clauses)
  ;; Evaluate FORM; on SIGNAL, run the first matching (TYPE LAMBDA-LIST . BODY).
  (with-ps-gensyms (local-handlers args-to-handler tag)
    `(let* ((,local-handlers
             (list ,@(mapcar #'(lambda (clause)
                                 (destructuring-bind (type lambda-list &body body)
                                     clause
                                   ;; todo strip out :report, :interactive, :test
                                   `(create 'type ,type
                                            'fn (lambda ()
                                                  (let ((,args-to-handler arguments))
                                                    (throw (create 'ps-signal-p t
                                                                   'ps-signal-tag ',tag
                                                                   'continuation (lambda ()
                                                                                   (apply (lambda ,lambda-list
                                                                                            ,@body)
                                                                                          ,args-to-handler)))))))))
                             clauses))))
       (ps:try (let ((*active-handlers* (append ,local-handlers *active-handlers*)))
                 (declare (special *active-handlers*))
                 ,form)
               (:catch (err)
                 (if (and err (getprop err 'ps-signal-p) (eql ',tag (getprop err 'ps-signal-tag)))
                     (funcall (getprop err 'continuation))
                     (throw err)))))))


;; the following is a lot more like handler-case
;       (ps:try
;        (progn ,@body)))))
;        (:catch (err)
;          (invoke-handler-or-rethrow err ,activated-handlers ,original-handlers))))))
