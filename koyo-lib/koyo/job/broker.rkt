#lang racket/base

(require component
         db
         racket/contract/base
         racket/match
         racket/sequence
         "../database.rkt"
         "query.rkt"
         "schema.rkt"
         "serialize.rkt")

(provide
 (contract-out
  [current-broker (parameter/c (or/c #f broker?))]
  [make-broker (-> database? broker?)])

 broker?
 broker-borrow-connection
 broker-release-connection
 broker-enqueue!
 broker-dequeue!
 broker-requeue!
 broker-mark-done!
 broker-mark-done+store!
 broker-mark-failed!
 broker-mark-for-retry!
 broker-perform-maintenance!
 broker-register-worker!
 broker-unregister-worker!
 broker-lookup-job-result)

(struct broker (database)
  #:transparent
  #:methods gen:component
  [(define (component-start b)
     (begin0 b
       (ensure-latest-schema! (broker-database b))))])

(define current-broker
  (make-parameter #f))

(define (make-broker database)
  (-> database? broker?)
  (broker database))

(define (broker-borrow-connection b)
  (database-borrow-connection (broker-database b)))

(define (broker-release-connection b conn)
  (database-release-connection (broker-database b) conn))

(define (broker-enqueue! b queue job priority scheduled-at arguments)
  (with-database-connection [conn (broker-database b)]
    (for/first ([(id _) (in-row conn
                                enqueue-stmt
                                queue
                                (symbol->string job)
                                (serialize arguments)
                                priority
                                (->sql-timestamp scheduled-at))])
      id)))

(define (broker-dequeue! b worker-id queue [n 1])
  (with-database-transaction [conn (broker-database b)]
    (begin0 (query-rows conn dequeue-stmt worker-id queue n)
      (query-exec conn heartbeat-stmt worker-id))))

(define (broker-requeue! b worker-id job-ids)
  (with-database-transaction [conn (broker-database b)]
    (begin0 (query-rows conn requeue-stmt job-ids)
      (query-exec conn heartbeat-stmt worker-id))))

(define (broker-mark-done! b id)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn mark-done-stmt id)))

(define (broker-mark-done+store! b id data)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn mark-done-and-store-result-stmt id data)))

(define (broker-mark-failed! b id)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn mark-failed-stmt id)))

(define (broker-mark-for-retry! b id moment)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn mark-for-retry-stmt id (->sql-timestamp moment))))

(define (broker-perform-maintenance! b id)
  (with-database-transaction [conn (broker-database b)]
    (query-exec conn heartbeat-stmt id)
    (query-exec conn unregister-stale-workers-stmt)))

(define (broker-register-worker! b pid hostname)
  (with-database-transaction [conn (broker-database b)]
    (define id (query-value conn register-worker-stmt pid hostname))
    (begin0 id
      (broker-perform-maintenance! b id))))

(define (broker-unregister-worker! b id)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn unregister-worker-stmt id)))

(define (broker-lookup-job-result who b id pending-result)
  (match (with-database-connection [conn (broker-database b)]
           (query-row conn lookup-job-result-stmt id))
    [#f (error who "job not found")]
    [(vector (or "ready" "running") _) (pending-result)]
    [(vector "failed" _) (error who "job failed")]
    [(vector "done" (? sql-null?)) (error who "job did not store a result")]
    [(vector "done" data) (apply values (deserialize data))]))


;; for the admin ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(provide
 (struct-out worker-meta)
 broker-workers

 (struct-out queue-meta)
 broker-queues

 (struct-out job-meta)
 broker-job
 broker-jobs
 broker-delete!)

(struct worker-meta (id pid hostname heartbeat up-since)
  #:transparent)

(define (broker-workers b)
  (with-database-connection [conn (broker-database b)]
    (sequence->list (sequence-map worker-meta (in-rows conn list-workers-stmt)))))

(struct queue-meta (id total-ready total-running total-done total-failed)
  #:transparent)

(define (broker-queues b)
  (with-database-connection [conn (broker-database b)]
    (sequence->list (sequence-map queue-meta (in-rows conn list-queues-stmt)))))

(struct job-meta (id queue job arguments status priority attempts created-at scheduled-at started-at worker-id)
  #:transparent)

(define (broker-job b id)
  (with-database-connection [conn (broker-database b)]
    (for/first ([job (in-jobs conn lookup-job-stmt id)])
      job)))

(define (broker-jobs b [queue sql-null] [cursor -1] [statuses sql-null])
  (with-database-connection [conn (broker-database b)]
    (for/list ([job (in-jobs conn latest-jobs-stmt queue cursor statuses)])
      job)))

(define (broker-delete! b id)
  (with-database-connection [conn (broker-database b)]
    (query-exec conn delete-stmt id)))

(define (make-job-meta id queue job arguments status priority attempts created-at scheduled-at started-at worker-id)
  (job-meta id queue job (deserialize arguments) status priority attempts created-at scheduled-at started-at worker-id))

(define (in-jobs conn q . args)
  (sequence-map make-job-meta (apply in-rows conn q args)))
