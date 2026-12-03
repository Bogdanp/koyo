#lang racket/base

(require component
         component/testing
         db
         gregor
         koyo/database
         koyo/job
         koyo/job/broker
         koyo/job/serialize
         racket/async-channel
         racket/match
         rackunit
         "common.rkt")

(provide
 worker-system
 job-tests)

(define messages
  (make-async-channel))

(define-system worker
  [broker (database) make-broker]
  [database make-test-database]
  [worker (broker) (make-worker-factory)])

(define-job (add x y)
  (+ x y))

(define add+store-ready (make-semaphore))

(define-job (add+store x y)
  #:store-result? #t
  (semaphore-wait add+store-ready)
  (+ x y))

(define-job (store-multiple . args)
  #:store-result? #t
  (apply values args))

(define-job (publish message)
  (async-channel-put messages message))

(define retried? #f)
(define-job (do-retry-once)
  (cond
    [retried?
     (async-channel-put messages 'retried)]

    [else
     (set! retried? #t)
     (retry! 5000)]))

(define recursive-done
  (make-semaphore))

(define-job (recursive n)
  (cond
    [(zero? n)
     (semaphore-post recursive-done)]
    [else
     (schedule-at
      (+seconds (now/moment) 1)
      (recursive (sub1 n)))]))

(define job-tests
  (test-suite
   "job"

   (system-test-suite job
     ([broker (database) make-broker]
      [database make-test-database])

     #:before
     (lambda ()
       (with-database-connection [conn database]
         (query-exec conn "truncate table koyo_jobs")))

     (test-case "jobs can be executed synchronously"
       (parameterize ([execute-jobs-synchronously? #t])
         (check-false (add 1 2))
         (semaphore-post add+store-ready)
         (check-false (add+store 1 2))))

     (test-case "jobs can be {en,de}queued"
       (parameterize ([current-broker broker])
         (check-not-false (add 1 2)))

       (match-define (list (vector id _queue _job arguments _attempts))
         (broker-dequeue! broker 0 "default"))

       (check-equal?
        (list null null '(1 2))
        (deserialize arguments))

       (broker-mark-done! broker id)
       (check-equal? (broker-dequeue! broker 0 "default") null))

     (test-case "jobs can be scheduled for later"
       (define t0 (now/moment))
       (define id
         (parameterize ([current-broker broker])
           (schedule-at
            (+days t0 30)
            (add 1 2))))

       (define t1
        (sql-timestamp->moment
         (with-database-connection [conn database]
           (query-value conn "select scheduled_at from koyo_jobs where id = $1" id))))

       ;; Going to and from PG, microseconds get lost so this has the
       ;; effect of truncating t0 in the exact same way that t1 is.
       ;; Janky but effective.
       (define t0*
         (sql-timestamp->moment
          (with-database-connection [conn database]
            (query-value conn "select $1::timestamptz" (->sql-timestamp t0)))))

       (check-equal?
        (days-between t0* t1)
        30)))

   (let ([broker #f]
         [database #f])
     (test-suite
      "worker"

      #:before
      (lambda ()
        (system-start worker-system)
        (set! broker (system-ref worker-system 'broker))
        (set! database (system-ref worker-system 'database))
        (with-database-connection [conn database]
          (query-exec conn "truncate table koyo_jobs")))

      #:after
      (lambda ()
        (system-stop worker-system))

      (test-case "jobs can be executed"
        (parameterize ([current-broker broker])
          (publish 'hello)
          (check-equal? (sync messages) 'hello)))

      (test-case "jobs can be retried"
        (parameterize ([current-broker broker])
          (do-retry-once)
          (check-equal? (sync messages) 'retried)))

     (test-case "jobs can be scheduled recursively"
       (parameterize ([current-broker broker])
         (recursive 1))
       (check-not-false (sync/timeout 60 recursive-done)))

     (test-case "jobs can store individual values"
       (parameterize ([current-broker broker])
         (define id (add+store 1 2))
         (check-exn
          #rx"result pending"
          (λ () (get-job-result id)))
         (semaphore-post add+store-ready)
         (check-equal? (poll-job-result id) 3)))

     (test-case "jobs can store multiple values"
       (parameterize ([current-broker broker])
         (define id (store-multiple 1 2 3))
         (define-values (a b c)
           (poll-job-result id))
         (check-equal? a 1)
         (check-equal? b 2)
         (check-equal? c 3)))))))

(define (poll-job-result id [timeout 5])
  (define pending (gensym))
  (define deadline
    (+ (current-inexact-monotonic-milliseconds)
       (* timeout 1000)))
  (let loop ()
    (when ((current-inexact-monotonic-milliseconds) . > . deadline)
      (fail "deadline exceeded"))
    (call-with-values
     (lambda ()
       (get-job-result id (λ () pending)))
     (match-lambda*
       [(list (== pending))
        (sleep 0.05)
        (loop)]
       [res-values
        (apply values res-values)]))))

(module+ test
  (require rackunit/text-ui)
  (when (equal? (getenv "KOYO_DATABASE_TESTS") "x")
    (run-tests job-tests)))
