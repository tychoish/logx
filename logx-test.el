;;; logx-test.el --- ERT helpers for capturing logx events -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, logging
;; URL: https://github.com/tychoish/logx

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Hermetic ERT capture and filtering helpers for tests that exercise
;; `logx' structured logging.
;;
;; Public API:
;; - `with-logx-captured-events'
;; - `logx-test-events-matching'
;; - `logx-test-messages'

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'logx)

(defun logx-test--parse-spec (spec)
  "Parse SPEC for `with-logx-captured-events'.
SPEC is either VAR or (VAR &key min-level category (suppress-echo t)).
Returns a plist with `:var', `:has-min-level', `:min-level',
`:category', and `:suppress-echo'."
  (unless (or (symbolp spec) (consp spec))
    (error "Invalid `with-logx-captured-events' spec: %S" spec))
  (let ((var (if (consp spec) (car spec) spec))
        (opts (and (consp spec) (cdr spec))))
    (when (or (not (symbolp var)) (booleanp var) (keywordp var))
      (error "Invalid capture variable in spec: %S" spec))
    (unless (zerop (mod (length opts) 2))
      (error "Odd number of option arguments in spec: %S" spec))
    (let ((tail opts))
      (while tail
        (unless (memq (car tail) '(:min-level :category :suppress-echo))
          (error "Unknown `with-logx-captured-events' option: %S" (car tail)))
        (setq tail (cddr tail))))
    (list :var var
          :has-min-level (and (plist-member opts :min-level) t)
          :min-level (plist-get opts :min-level)
          :category (plist-get opts :category)
          :suppress-echo (if (plist-member opts :suppress-echo)
                             (plist-get opts :suppress-echo)
                           t))))

(defun logx-test--event-matches-p (event level min-weight cat-name msg-regexp)
  "Return non-nil when EVENT satisfies the given filter constraints.
LEVEL is an exact severity symbol or nil.  MIN-WEIGHT is a numeric
severity weight or nil.  CAT-NAME is a normalized category string or
nil.  MSG-REGEXP is a regular expression string or nil."
  (let ((ev-lvl (plist-get event :lvl))
        (ev-cat (plist-get event :cat))
        (ev-msg (plist-get event :msg)))
    (and (or (null level)
             (eq ev-lvl level))
         (or (null min-weight)
             (>= (logx-level-weight ev-lvl) min-weight))
         (or (null cat-name)
             (and ev-cat
                  (equal (logx--normalize-name ev-cat) cat-name)))
         (or (null msg-regexp)
             (and (stringp ev-msg)
                  (string-match-p msg-regexp ev-msg))))))

(defmacro with-logx-captured-events (spec &rest body)
  "Evaluate BODY while hermetically capturing `logx' events.
SPEC is either VAR (a symbol) or a list of the form
  (VAR &key min-level category (suppress-echo t)).

VAR is bound to a list of captured event plists in chronological order
and remains readable in chronological order throughout BODY.

Hermetically binds `logx--ring' (fresh ring), `logx--ring-seq' (0),
`logx-async-mode' (nil), `logx--backends' (nil),
`logx--active-subscribers' (nil), `logx-event-hook' (capture hook), and
`logx--suppress-echo-subscriber-p' (SUPPRESS-ECHO).  `logx-default-level'
is bound to MIN-LEVEL only when `:min-level' is supplied in SPEC."
  (declare (indent 1) (debug (sexp body)))
  (let* ((parsed (logx-test--parse-spec spec))
         (var (plist-get parsed :var))
         (has-min-level (plist-get parsed :has-min-level))
         (min-level-form (plist-get parsed :min-level))
         (cat-form (plist-get parsed :category))
         (suppress-form (plist-get parsed :suppress-echo))
         (min-level-sym (make-symbol "min-level"))
         (min-weight-sym (make-symbol "min-weight"))
         (cat-sym (make-symbol "category"))
         (cat-name-sym (make-symbol "cat-name"))
         (tail-sym (make-symbol "tail"))
         (ev-sym (make-symbol "event"))
         (cell-sym (make-symbol "cell")))
    `(let* (,@(when has-min-level
                `((,min-level-sym ,min-level-form)
                  (logx-default-level ,min-level-sym)))
            (,min-weight-sym ,(when has-min-level
                                `(and ,min-level-sym
                                      (logx-level-weight ,min-level-sym))))
            (,cat-sym ,cat-form)
            (,cat-name-sym (and ,cat-sym (logx--normalize-name ,cat-sym)))
            (,var nil)
            (,tail-sym nil)
            (logx--ring (make-ring (or logx-ring-buffer-size 10000)))
            (logx--ring-seq 0)
            (logx-async-mode nil)
            (logx--backends nil)
            (logx--active-subscribers nil)
            (logx--suppress-echo-subscriber-p ,suppress-form)
            (logx-event-hook
             (list (lambda (,ev-sym)
                     (when (logx-test--event-matches-p
                            ,ev-sym nil ,min-weight-sym ,cat-name-sym nil)
                       (let ((,cell-sym (list ,ev-sym)))
                         (if ,tail-sym
                             (setcdr ,tail-sym ,cell-sym)
                           (setq ,var ,cell-sym))
                         (setq ,tail-sym ,cell-sym)))))))
       ,@body)))

(cl-defun logx-test-events-matching (events &key level min-level cat msg)
  "Return the subset of EVENTS matching the given filter criteria.
LEVEL matches the exact `:lvl' symbol.  MIN-LEVEL keeps events whose
`logx-level-weight' is at least that of MIN-LEVEL.  CAT matches `:cat'
as a symbol, keyword, or string.  MSG is a regexp matched against `:msg'."
  (let ((min-weight (and min-level (logx-level-weight min-level)))
        (cat-name (and cat (logx--normalize-name cat))))
    (seq-filter (lambda (event)
                  (logx-test--event-matches-p
                   event level min-weight cat-name msg))
                events)))

(defun logx-test-messages (events &rest filter-args)
  "Return the `:msg' strings from EVENTS matching FILTER-ARGS.
FILTER-ARGS are passed to `logx-test-events-matching'."
  (seq-map (lambda (event) (plist-get event :msg))
           (apply #'logx-test-events-matching events filter-args)))

(provide 'logx-test)
;;; logx-test.el ends here
