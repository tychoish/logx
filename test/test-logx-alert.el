;;; test-logx-alert.el --- Tests for logx-alert -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Package-Requires: ((emacs "29.1"))

;;; Code:

(require 'ert)
(require 'logx)
(require 'logx-alert)

(defvar alert-styles)

(ert-deftest test-logx-alert-sink-severities ()
  "Verify alert severity mapping to logx levels."
  (let ((received nil))
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (lvl cat msg src data)
                 (push (list :lvl lvl :cat cat :msg msg :src src :data data) received))))
      ;; emergency -> fatal
      (logx-alert-sink '(:message "System dying" :severity emergency :category sys))
      (should (equal (plist-get (car received) :lvl) 'fatal))
      (should (equal (plist-get (car received) :cat) 'sys))
      (should (equal (plist-get (car received) :msg) "System dying"))

      ;; urgent -> alert
      (logx-alert-sink '(:message "Action needed" :severity urgent :category ops))
      (should (equal (plist-get (car received) :lvl) 'alert))

      ;; high -> critical
      (logx-alert-sink '(:message "Service impaired" :severity high :category db))
      (should (equal (plist-get (car received) :lvl) 'critical))

      ;; moderate -> warn
      (logx-alert-sink '(:message "Disk space low" :severity moderate :category disk))
      (should (equal (plist-get (car received) :lvl) 'warn))

      ;; low -> debug
      (logx-alert-sink '(:message "Minor detail" :severity low :category debug))
      (should (equal (plist-get (car received) :lvl) 'debug))

      ;; default/normal -> info
      (logx-alert-sink '(:message "Task done" :severity normal :category task))
      (should (equal (plist-get (car received) :lvl) 'info)))))

(ert-deftest test-logx-alert-sink-title-formatting ()
  "Verify that title is prefixed when present."
  (let ((captured nil))
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (_lvl _cat msg _src _data)
                 (setq captured msg))))
      (logx-alert-sink '(:title "AlertTitle" :message "AlertMessage"))
      (should (equal captured "[AlertTitle] AlertMessage"))

      (logx-alert-sink '(:message "AlertMessageOnly"))
      (should (equal captured "AlertMessageOnly"))

      ;; Title only (no message)
      (logx-alert-sink '(:title "AlertTitleOnly"))
      (should (equal captured "[AlertTitleOnly]"))

      ;; Neither title nor message
      (logx-alert-sink '(:severity high))
      (should (equal captured "Alert notification")))))

(ert-deftest test-logx-alert-register ()
  "Verify `logx-alert-register' and `logx-alert-echo-register' independently."
  (let ((registered nil))
    (cl-letf (((symbol-function 'alert-define-style)
               (lambda (name &rest args)
                 (push (cons name args) registered))))
      (logx-alert-register)
      (should (assq 'logx registered))
      (should-not (assq 'echo-area-only registered))
      (let ((logx-entry (assq 'logx registered)))
        (should (equal (plist-get (cdr logx-entry) :title) "Logx Structured Logger"))
        (should (equal (plist-get (cdr logx-entry) :notifier) #'logx-alert-sink)))

      (setq registered nil)
      (logx-alert-echo-register)
      (should (assq 'echo-area-only registered))
      (should-not (assq 'logx registered))
      (let ((echo-entry (assq 'echo-area-only registered)))
        (should (equal (plist-get (cdr echo-entry) :notifier) #'logx-alert-echo-sink))
        (should (equal (plist-get (cdr echo-entry) :remover) #'logx-alert-echo-remove))))))

(ert-deftest test-logx-alert-echo-sink-and-remove ()
  "Verify `echo-area-only' alert sink and remover do not touch `*Messages*'."
  (let ((captured nil)
        (logx-echo-enabled t)
        (logx-echo-log-to-messages nil)
        (inhibit-message nil)
        (message-log-max 500))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (list :fmt fmt :args args :log-max message-log-max)
                       captured))))
      (logx-alert-echo-sink '(:title "Arch" :message "Done"))
      (should (= (length captured) 1))
      (should (equal (plist-get (car captured) :args) '("[Arch] Done")))
      (should-not (plist-get (car captured) :log-max))

      (logx-alert-echo-remove nil)
      (should-not (plist-get (car captured) :fmt))
      (should-not (plist-get (car captured) :log-max)))))

(ert-deftest test-logx-alert-deregister ()
  "Verify deregistration removes only its own style from `alert-styles'."
  (let ((alert-styles '((logx :title "Logx")
                        (echo-area-only :title "Echo")
                        (other :title "Other"))))
    (logx-alert-deregister)
    (should-not (assq 'logx alert-styles))
    (should (assq 'echo-area-only alert-styles))
    (should (assq 'other alert-styles))
    (logx-alert-echo-deregister)
    (should-not (assq 'echo-area-only alert-styles))
    (should (assq 'other alert-styles))))

(ert-deftest test-logx-alert-mode-when-alert-loaded ()
  "Enabling each alert minor mode registers only its own style."
  (let ((logx-alert-mode nil)
        (logx-alert-echo-mode nil)
        (registered nil)
        (alert-styles nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feat &rest _) (eq feat 'alert)))
              ((symbol-function 'alert-define-style)
               (lambda (name &rest args)
                 (push (cons name args) registered))))
      (logx-alert-mode 1)
      (should (assq 'logx registered))
      (should-not (assq 'echo-area-only registered))
      (logx-alert-mode -1)
      (should-not logx-alert-mode)

      (setq registered nil)
      (logx-alert-echo-mode 1)
      (should (assq 'echo-area-only registered))
      (should-not (assq 'logx registered))
      (logx-alert-echo-mode -1)
      (should-not logx-alert-echo-mode))))

(ert-deftest test-logx-alert-mode-deferred-and-disable ()
  "Deferred hooks for `logx-alert-mode' and `logx-alert-echo-mode' stay separate."
  (let ((logx-alert-mode nil)
        (logx-alert-echo-mode nil)
        (after-load-functions nil)
        (alert-styles '((logx :title "Logx")
                        (echo-area-only :title "Echo"))))
    (cl-letf (((symbol-function 'featurep) (lambda (&rest _) nil)))
      (logx-alert-mode 1)
      (logx-alert-echo-mode 1)
      (should (memq #'logx-alert--after-load after-load-functions))
      (should (memq #'logx-alert-echo--after-load after-load-functions))
      (logx-alert-mode -1)
      (should-not (memq #'logx-alert--after-load after-load-functions))
      (should (memq #'logx-alert-echo--after-load after-load-functions))
      (should-not (assq 'logx alert-styles))
      (should (assq 'echo-area-only alert-styles))
      (logx-alert-echo-mode -1)
      (should-not (memq #'logx-alert-echo--after-load after-load-functions))
      (should-not (assq 'echo-area-only alert-styles)))))

(provide 'test-logx-alert)
;;; test-logx-alert.el ends here
