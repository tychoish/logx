;;; test-logx-test.el --- Tests for logx-test -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Tests for `logx-test' capture and filtering helpers.

;;; Code:

(require 'ert)

(let ((repo-root (file-name-directory
                  (directory-file-name
                   (file-name-directory
                    (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path repo-root))

(require 'logx-test)

(ert-deftest test-logx-test-capture-bare-var-chronological ()
  "Bare symbol spec captures events in chronological order during body."
  (let ((logx-default-level 'debug)
        (mid-msgs nil)
        (final-result nil))
    (setq final-result
          (with-logx-captured-events events
            (logx-debug "first" :cat 'alpha)
            (logx-info "second" :cat 'beta)
            (setq mid-msgs (logx-test-messages events))
            (logx-warn "third" :cat 'gamma)
            (should (equal (logx-test-messages events)
                           '("first" "second" "third")))
            (should (equal (seq-map (lambda (ev) (plist-get ev :seq)) events)
                           '(1 2 3)))
            (should (equal (seq-map (lambda (ev) (plist-get ev :lvl)) events)
                           '(debug info warn)))
            'body-value))
    (should (equal mid-msgs '("first" "second")))
    (should (eq final-result 'body-value))))

(ert-deftest test-logx-test-capture-plist-spec-empty-opts ()
  "List spec with only VAR captures events identically to bare symbol."
  (let ((logx-default-level 'info))
    (with-logx-captured-events (events)
      (logx-info "one" :cat 'net)
      (logx-error "two" :cat 'net)
      (should (equal (logx-test-messages events) '("one" "two"))))))

(ert-deftest test-logx-test-capture-min-level-filtering ()
  "`:min-level' overrides `logx-default-level' and filters captured events."
  (let ((logx-default-level 'error))
    (with-logx-captured-events (events :min-level 'debug)
      (should (eq logx-default-level 'debug))
      (logx-debug "dbg" :cat 'svc)
      (logx-info "inf" :cat 'svc)
      (should (equal (logx-test-messages events) '("dbg" "inf")))))
  (let ((logx-default-level 'debug)
        (logx-category-levels '((override . debug))))
    (with-logx-captured-events (events :min-level 'warn)
      (should (eq logx-default-level 'warn))
      (logx-info "gated-info" :cat 'svc)
      (logx-info "override-info" :cat 'override)
      (logx--emit-event 'info 'svc "direct-info" nil nil)
      (logx-warn "kept-warn" :cat 'svc)
      (logx-error "kept-error" :cat 'svc)
      (should (equal (logx-test-messages events)
                     '("kept-warn" "kept-error"))))))

(ert-deftest test-logx-test-capture-omitted-min-level-preserves-default ()
  "Omitting `:min-level' keeps the outer `logx-default-level'."
  (let ((logx-default-level 'warn))
    (with-logx-captured-events (events :category 'auth)
      (should (eq logx-default-level 'warn))
      (logx-info "skipped" :cat 'auth)
      (logx-warn "kept" :cat 'auth)
      (should (equal (logx-test-messages events) '("kept"))))))

(ert-deftest test-logx-test-capture-category-filtering ()
  "`:category' filters by symbol, keyword, or string."
  (with-logx-captured-events (events :min-level 'debug :category 'auth)
    (logx-info "sym" :cat 'auth)
    (logx-info "str" :cat "auth")
    (logx-info "kw" :cat :auth)
    (logx-info "other" :cat 'db)
    (should (equal (logx-test-messages events) '("sym" "str" "kw"))))
  (with-logx-captured-events (events :min-level 'debug :category "db.pool")
    (logx-info "sym" :cat 'db.pool)
    (logx-info "str" :cat "db.pool")
    (logx-info "miss" :cat 'db)
    (should (equal (logx-test-messages events) '("sym" "str")))))

(ert-deftest test-logx-test-capture-suppress-echo ()
  "`:suppress-echo' defaults to t and honors explicit t and nil."
  (let ((logx--suppress-echo-subscriber-p nil))
    (with-logx-captured-events _events
      (should (eq logx--suppress-echo-subscriber-p t)))
    (with-logx-captured-events (_events :suppress-echo t)
      (should (eq logx--suppress-echo-subscriber-p t))))
  (let ((logx--suppress-echo-subscriber-p t))
    (with-logx-captured-events (_events :suppress-echo nil)
      (should-not logx--suppress-echo-subscriber-p))))

(ert-deftest test-logx-test-capture-hermeticity ()
  "Captured events and bindings do not leak into outer `logx' state."
  (let* ((outer-ring (make-ring 16))
         (outer-hook-calls nil)
         (outer-backend-calls nil)
         (outer-sub-calls nil)
         (logx--ring outer-ring)
         (logx--ring-seq 42)
         (logx-async-mode t)
         (logx--backends (list (cons 'outer
                                     (list :handler (lambda (evs)
                                                      (push evs outer-backend-calls))
                                           :enabled t))))
         (logx--active-subscribers (list (cons 'outer
                                               (lambda (ev)
                                                 (push ev outer-sub-calls)))))
         (logx-event-hook (list (lambda (ev)
                                  (push ev outer-hook-calls))))
         (logx-default-level 'error)
         (logx--suppress-echo-subscriber-p nil))
    (logx--ring-push '(:seq 42 :lvl info :cat outer :msg "pre"))
    (with-logx-captured-events (events :min-level 'debug)
      (should-not (eq logx--ring outer-ring))
      (should (= logx--ring-seq 0))
      (should-not logx-async-mode)
      (should-not logx--backends)
      (should-not logx--active-subscribers)
      (logx-info "inner-1" :cat 'test)
      (logx-warn "inner-2" :cat 'test)
      (should (= (length events) 2))
      (should (= (ring-length logx--ring) 2))
      (should (= logx--ring-seq 2)))
    (should (eq logx--ring outer-ring))
    (should (= (ring-length logx--ring) 1))
    (should (= logx--ring-seq 42))
    (should (eq logx-async-mode t))
    (should (assq 'outer logx--backends))
    (should (assq 'outer logx--active-subscribers))
    (should (eq logx-default-level 'error))
    (should-not logx--suppress-echo-subscriber-p)
    (should-not outer-hook-calls)
    (should-not outer-backend-calls)
    (should-not outer-sub-calls)))

(ert-deftest test-logx-test-capture-hermeticity-on-error ()
  "Outer `logx' state is restored even when BODY signals an error."
  (let ((outer-ring (make-ring 8))
        (logx--ring nil)
        (logx--ring-seq 7)
        (logx-event-hook '(dummy)))
    (setq logx--ring outer-ring)
    (should-error
     (with-logx-captured-events _events
       (logx-error "boom" :cat 'test)
       (error "Forced failure")))
    (should (eq logx--ring outer-ring))
    (should (= logx--ring-seq 7))
    (should (equal logx-event-hook '(dummy)))))

(ert-deftest test-logx-test-events-matching-and-messages ()
  "`logx-test-events-matching' and `logx-test-messages' apply all filters."
  (let ((events '((:lvl debug :cat auth :msg "debug token")
                  (:lvl info :cat "auth" :msg "login succeeded for alice")
                  (:lvl warn :cat :db :msg "slow query 42ms")
                  (:lvl error :cat auth :msg "login failed for bob")
                  (:lvl info :msg "missing category")
                  (:lvl info :cat auth :msg 12345))))
    (should (equal (logx-test-messages events :level 'info)
                   '("login succeeded for alice" "missing category" 12345)))
    (should (equal (logx-test-messages events :min-level 'warn)
                   '("slow query 42ms" "login failed for bob")))
    (should (equal (logx-test-messages events :min-level 'warning)
                   '("slow query 42ms" "login failed for bob")))
    (should (equal (logx-test-messages events :cat 'auth :msg "login")
                   '("login succeeded for alice" "login failed for bob")))
    (should (equal (logx-test-messages events :cat "auth" :level 'error)
                   '("login failed for bob")))
    (should (equal (logx-test-messages events :cat "db")
                   '("slow query 42ms")))
    (should (= (length (logx-test-events-matching
                        events :min-level 'info :cat 'auth :msg "alice"))
               1))
    (should (equal (logx-test-messages events :msg "query [0-9]+ms")
                   '("slow query 42ms")))
    (should-not (logx-test-events-matching events :level 'fatal))))

(ert-deftest test-logx-test-parse-spec-rejects-invalid ()
  "`logx-test--parse-spec' rejects malformed capture specs."
  (should-error (logx-test--parse-spec 42))
  (should-error (logx-test--parse-spec nil))
  (should-error (logx-test--parse-spec t))
  (should-error (logx-test--parse-spec :events))
  (should-error (logx-test--parse-spec '(events :min-level)))
  (should-error (logx-test--parse-spec '(events :bogus t))))

(provide 'test-logx-test)
;;; test-logx-test.el ends here
