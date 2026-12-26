;;; test-logx-view.el --- Tests for logx-view -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Package-Requires: ((emacs "29.1"))

;;; Code:

(require 'ert)
(require 'logx)
(require 'jsonl-view)
(require 'logx-view)

(ert-deftest test-logx-view-render-dotted-notices ()
  (should (stringp
           (logx-view-render-record
            '(:lvl warn :cat mailx.review :msg "Missing sent query"
              :notices (("no sent query" . "mailx-sent-query is unset")))))))

(ert-deftest test-logx-view-project-record ()
  "Verify record projection and field canonicalization."
  (let* ((raw '(:timestamp "2026-11-14T12:00:00Z"
                :severity "CRIT"
                :component "auth"
                :message "User login failed"
                :caller (:file "auth.el" :line 42)
                :uid 1001
                :ip "127.0.0.1"))
         (proj (logx-view-project-record raw)))
    (should (equal (plist-get proj :ts) "2026-11-14T12:00:00Z"))
    (should (equal (plist-get proj :lvl) 'critical))
    (should (equal (plist-get proj :cat) "auth"))
    (should (equal (plist-get proj :msg) "User login failed"))
    (should (equal (plist-get proj :src) '(:file "auth.el" :line 42)))
    (should (equal (plist-get (plist-get proj :data) :uid) 1001))
    (should (equal (plist-get (plist-get proj :data) :ip) "127.0.0.1"))))

(ert-deftest test-logx-view-project-record-aliases ()
  "Verify alias resolution for different logger schemas."
  (let* ((rec1 '(:level "alert" :logger "db" :msg "Out of memory"))
         (p1 (logx-view-project-record rec1)))
    (should (equal (plist-get p1 :lvl) 'alert))
    (should (equal (plist-get p1 :cat) "db"))
    (should (equal (plist-get p1 :msg) "Out of memory")))

  (let* ((rec2 '(:log_level "emerg" :subsystem "kernel" :event "Panic"))
         (p2 (logx-view-project-record rec2)))
    (should (equal (plist-get p2 :lvl) 'fatal))
    (should (equal (plist-get p2 :cat) "kernel"))
    (should (equal (plist-get p2 :msg) "Panic"))))

(ert-deftest test-logx-view-render-record-properties ()
  "Verify rendered line has proper text properties."
  (let* ((rec '(:ts 1700000000.0 :lvl warn :cat test :msg "Warning test" :code 404))
         (rendered (logx-view-render-record rec)))
    (should (stringp rendered))
    (should (string-match-p "WARN" rendered))
    (should (string-match-p "test:" rendered))
    (should (string-match-p "Warning test" rendered))
    (should (string-match-p "code: 404" rendered))
    ;; Verify metadata text properties preserved on the string
    (should (equal (get-text-property 0 'logx-lvl rendered) 'warn))
    (should (equal (get-text-property 0 'logx-cat rendered) 'test))
    (should (equal (get-text-property 0 'logx-ts rendered) 1700000000.0))))

(ert-deftest test-logx-view-filtering ()
  "Verify interactive severity and category filtering."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record '(:ts 100.0 :lvl debug :cat app :msg "d1")))
      (insert (logx-view-render-record '(:ts 101.0 :lvl info :cat sys :msg "i1")))
      (insert (logx-view-render-record '(:ts 102.0 :lvl warn :cat app :msg "w1")))
      (insert (logx-view-render-record '(:ts 103.0 :lvl error :cat sys :msg "e1"))))

    ;; Filter by level: error (should hide debug, info, warn)
    (logx-view-filter-level 'error)
    (goto-char (point-min))
    (should (invisible-p (point))) ;; debug is hidden
    (forward-line 1)
    (should (invisible-p (point))) ;; info is hidden
    (forward-line 1)
    (should (invisible-p (point))) ;; warn is hidden
    (forward-line 1)
    (should-not (invisible-p (point))) ;; error is visible

    ;; Clear filters
    (logx-view-clear-filters)
    (goto-char (point-min))
    (should-not (invisible-p (point)))
    (forward-line 1)
    (should-not (invisible-p (point)))

    ;; Filter by category regex: sys
    (logx-view-filter-category "sys")
    (goto-char (point-min))
    (should (invisible-p (point))) ;; app debug hidden
    (forward-line 1)
    (should-not (invisible-p (point))) ;; sys info visible
    (forward-line 1)
    (should (invisible-p (point))) ;; app warn hidden
    (forward-line 1)
    (should-not (invisible-p (point))) ;; sys error visible
    ))

(ert-deftest test-logx-view-cycle-timestamp ()
  "Verify cycling timestamp display formats."
  (with-temp-buffer
    (logx-view-mode)
    (setq logx-view-timestamp-mode :time)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record '(:ts 1700000000.0 :lvl info :cat app :msg "hello"))))
    (should (eq logx-view-timestamp-mode :time))

    (logx-view-cycle-timestamp-mode)
    (should (eq logx-view-timestamp-mode :delta))

    (logx-view-cycle-timestamp-mode)
    (should (eq logx-view-timestamp-mode :iso))

    (logx-view-cycle-timestamp-mode)
    (should (eq logx-view-timestamp-mode :time))))

(ert-deftest test-logx-view-live-batch-flushing ()
  "Verify batch delivery to live viewer buffers."
  (let ((buf (get-buffer-create "*test-logx-view-batch*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (logx-view-mode)
            (erase-buffer))
          (logx-view-register-viewer buf)

          ;; Mock window visibility for test buffer
          (cl-letf (((symbol-function 'get-buffer-window)
                     (lambda (b &optional _all)
                       (if (eq b buf) 'pseudo-window nil))))
            ;; Emit events via logx
            (logx--emit-event 'info 'batch "Event 1" nil '(:val 1))
            (logx--emit-event 'warn 'batch "Event 2" nil '(:val 2))

            ;; Trigger flush synchronously
            (logx-view--flush-active-viewers)

            (with-current-buffer buf
              (let ((content (buffer-string)))
                (should (string-match-p "Event 1" content))
                (should (string-match-p "Event 2" content))))))
      (logx-view-unregister-viewer buf)
      (kill-buffer buf))))

(ert-deftest test-logx-view-combined-filters ()
  "Verify level, category, and predicate filters compose cleanly."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record '(:ts 100.0 :lvl info :cat sys :msg "sys info" :tag "prod")))
      (insert (logx-view-render-record '(:ts 101.0 :lvl error :cat sys :msg "sys err" :tag "staging")))
      (insert (logx-view-render-record '(:ts 102.0 :lvl error :cat sys :msg "sys err prod" :tag "prod")))
      (insert (logx-view-render-record '(:ts 103.0 :lvl error :cat app :msg "app err prod" :tag "prod"))))

    ;; Apply level error + category sys + custom predicate (tag == prod)
    (setq logx-view-min-level 'error
          logx-view-category-filter "sys"
          jsonl-view-filter-predicate (lambda (rec) (equal (plist-get rec :tag) "prod")))
    (logx-view--apply-filters)

    ;; Line 1: info (hidden by level)
    (goto-char (point-min))
    (should (invisible-p (point)))

    ;; Line 2: staging (hidden by tag predicate)
    (forward-line 1)
    (should (invisible-p (point)))

    ;; Line 3: error + sys + prod (VISIBLE)
    (forward-line 1)
    (should-not (invisible-p (point)))

    ;; Line 4: app (hidden by category filter)
    (forward-line 1)
    (should (invisible-p (point)))))

(ert-deftest test-logx-view-cleanup-on-kill ()
  "Verify killing last viewer cancels timer and clears pending events."
  (let ((buf (get-buffer-create "*test-logx-view-kill*")))
    (with-current-buffer buf
      (logx-view-mode))
    (logx-view-register-viewer buf)
    (logx--emit-event 'info 'test "Pending ev" nil nil)
    (should logx-view--pending-events)
    ;; Kill the buffer
    (kill-buffer buf)
    ;; active viewers should be empty, timer nil, pending events nil
    (should-not logx-view--active-viewers)
    (should-not logx-view--flush-timer)
    (should-not logx-view--pending-events)))

(ert-deftest test-logx-view-fork-buffer ()
  "Verify logx-fork-filtered-buffer creates a filtered live buffer."
  (let ((logx--ring (make-ring 10)))
    (logx--ring-push '(:seq 1 :lvl info :cat "net" :msg "Net info"))
    (logx--ring-push '(:seq 2 :lvl error :cat "net" :msg "Net error"))
    (logx--ring-push '(:seq 3 :lvl error :cat "fs" :msg "FS error"))
    (let ((forked-buf (logx-fork-filtered-buffer "test-net-err"
                                                 (lambda (ev)
                                                   (and (eq (plist-get ev :lvl) 'error)
                                                        (equal (plist-get ev :cat) "net"))))))
      (unwind-protect
          (with-current-buffer forked-buf
            (let ((content (buffer-string)))
              (should-not (string-match-p "Net info" content))
              (should (string-match-p "Net error" content))
              (should-not (string-match-p "FS error" content))))
        (kill-buffer forked-buf)))))

(ert-deftest test-logx-view-omit-nil-fields ()
  "Verify nil and :null fields are omitted from projected data and rendered output."
  (let* ((rec '(:seq 5012 :ts 100.0 :lvl info :cat root :msg "hello"
                :src (:file "test.el" :line 10) :data nil :extra_nil nil :other :null :valid 42))
         (proj (logx-view-project-record rec))
         (rendered (logx-view-render-record rec)))
    ;; In projection, data should only contain non-nil fields
    (should (equal (plist-get proj :data) '(:seq 5012 :valid 42)))
    ;; Rendered text should not contain "data: nil" or "extra_nil:" or "other:"
    (should-not (string-match-p "data: nil" rendered))
    (should-not (string-match-p "extra_nil" rendered))
    (should-not (string-match-p "other" rendered))
    (should (string-match-p "seq: 5012" rendered))
    (should (string-match-p "valid: 42" rendered))))

(ert-deftest test-logx-view-source-whitespace-not-underlined ()
  "Verify whitespace before source button is not part of the button."
  (let* ((rec '(:seq 1 :ts 100.0 :lvl info :cat root :msg "hi" :src (:file "test.el" :line 10)))
         (rendered (logx-view-render-record rec))
         (src-pos (string-match "test\\.el:10" rendered)))
    (should src-pos)
    ;; The character right before the button is a space and should NOT have the button property or link face
    (let ((space-pos (1- src-pos)))
      (should-not (get-text-property space-pos 'button rendered))
      (should-not (eq (get-text-property space-pos 'face rendered) 'logx-view-source-link)))))

(ert-deftest test-logx-view-background-buffer-flush ()
  "Verify events are delivered to active viewer buffers even when not visible in a window."
  (let ((buf (get-buffer-create "*test-logx-view-bg*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (logx-view-mode))
          (logx-view-register-viewer buf)
          ;; Ensure buffer has no visible window
          (should-not (get-buffer-window buf 'visible))
          ;; Push event
          (logx--emit-event 'info 'bg "Background message" nil '(:val 99))
          ;; Flush
          (logx-view--flush-active-viewers)
          ;; Buffer should contain the rendered event
          (with-current-buffer buf
            (should (string-match-p "Background message" (buffer-string)))
            (should (string-match-p "data:" (buffer-string)))))
      (kill-buffer buf))))

(ert-deftest test-logx-view-refresh ()
  "Verify logx-view-refresh restores ring buffer contents."
  (let ((buf (get-buffer-create "*test-logx-refresh*"))
        (logx--ring (make-ring 10)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (logx-view-mode))
          (logx--ring-push '(:seq 1 :lvl info :cat "r" :msg "Msg 1"))
          (logx--ring-push '(:seq 2 :lvl info :cat "r" :msg "Msg 2"))
          (with-current-buffer buf
            (logx-view-refresh)
            (should (string-match-p "Msg 1" (buffer-string)))
            (should (string-match-p "Msg 2" (buffer-string)))))
      (kill-buffer buf))))

(ert-deftest test-logx-view-fn-source-label ()
  "Verify that source link formats file:fn when line is nil, and does not format file:1."
  (let* ((rec1 '(:seq 1 :ts 100.0 :lvl info :cat root :msg "test"
                 :src (:file "test.el" :line nil :fn my-func)))
         (rec2 '(:seq 2 :ts 100.0 :lvl info :cat root :msg "test"
                 :src (:file "test.el" :line nil :fn nil)))
         (rendered1 (logx-view-render-record rec1))
         (rendered2 (logx-view-render-record rec2)))
    (should (string-match-p "test\\.el:my-func" rendered1))
    (should-not (string-match-p "test\\.el:1" rendered1))
    (should (string-match-p "test\\.el\n" rendered2))))

(ert-deftest test-logx-view-popup-lifecycle-and-interaction ()
  "Verify logx-view-popup displays at bottom without focus and keeps on interaction."
  (save-window-excursion
    (let ((origin (selected-window))
          (logx-view-popup-seconds 60)
          (logx--ring (make-ring 10))
          (buf-name "*test-logx-popup*"))
      (logx--ring-push '(:seq 1 :lvl info :cat "popup" :msg "Popup log line"))
      (unwind-protect
          (let* ((buf (logx-view-popup buf-name))
                 (popup (get-buffer-window buf)))
            (should (window-live-p popup))
            (should (eq (selected-window) origin))
            (should (eq (window-parameter popup 'window-side) 'bottom))
            (should (timerp (window-parameter popup 'logx-view-timer)))
            ;; Scrolling keeps popup open by canceling dismissal timer
            (with-current-buffer buf
              (let ((this-command 'scroll-up-command))
                (logx-view--keep-scrolled-popup popup (point-min))))
            (should-not (window-parameter popup 'logx-view-timer))
            ;; Dismiss closes non-selected popup window
            (logx-view--dismiss-popup popup buf)
            (should-not (get-buffer-window buf)))
        (when-let* ((buf (get-buffer buf-name)))
          (kill-buffer buf))))))

(ert-deftest test-logx-view-format-jsonl-and-colorization ()
  "Verify switching to `jsonl' renders colorized valid JSON preserving properties."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record
               '(:seq 1 :ts 1700000000.0 :lvl warn :cat sprite :msg "slow op" :data (:dur 0.2)))))
    (logx-view-set-format-jsonl)
    (should (eq logx-view-display-format 'jsonl))
    (goto-char (point-min))
    (let* ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
           (parsed (json-parse-string line :object-type 'plist)))
      (should (equal (plist-get parsed :lvl) "warn"))
      (should (equal (plist-get parsed :cat) "sprite"))
      (should (equal (plist-get parsed :msg) "slow op")))
    ;; Verify semantic faces applied on keys, level, category, number
    (goto-char (point-min))
    (should (search-forward "\"lvl\"" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face) 'logx-view-key))
    (should (search-forward "\"warn\"" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face) 'logx-view-level-warn))
    (should (search-forward "\"sprite\"" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face) 'logx-view-category))
    (should (search-forward "0.2" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face) 'font-lock-constant-face))))

(ert-deftest test-logx-view-pretty-json-and-counts ()
  "Verify `pretty-json' multi-line records count as single events and filter cleanly."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record '(:seq 1 :ts 100.0 :lvl debug :cat app :msg "d1")))
      (insert (logx-view-render-record '(:seq 2 :ts 101.0 :lvl error :cat sys :msg "e1"))))
    (logx-view-set-format-pretty-json)
    (should (equal (logx-view--record-counts) '(2 . 2)))
    (logx-view-filter-level 'error)
    (should (equal (logx-view--record-counts) '(2 . 1)))
    (goto-char (point-min))
    (should (invisible-p (point)))
    ;; Continuation lines of first pretty-json record are also hidden
    (forward-line 2)
    (should (invisible-p (point)))
    ;; Second record starts with error and is visible
    (should (search-forward "\"e1\"" nil t))
    (should-not (invisible-p (match-beginning 0)))))

(ert-deftest test-logx-view-toggle-data-source-and-compact ()
  "Verify compact format and toggling data/source visibility."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record
               '(:seq 1 :ts 100.0 :lvl info :cat app :msg "hi"
                 :src (:file "app.el" :line 9) :k 42))))
    (should (string-match-p "k: 42" (buffer-string)))
    (should (string-match-p "app\\.el:9" (buffer-string)))
    (logx-view-toggle-data)
    (should-not (string-match-p "k: 42" (buffer-string)))
    (should (string-match-p "app\\.el:9" (buffer-string)))
    (logx-view-toggle-source)
    (should-not (string-match-p "app\\.el:9" (buffer-string)))
    (logx-view-toggle-data)
    (logx-view-set-format-compact)
    (should-not (string-match-p "k: 42" (buffer-string)))))

(ert-deftest test-logx-view-mode-line-commentary ()
  "Verify right-hand mode-line commentary tracks format, counts, and filters."
  (with-temp-buffer
    (logx-view-mode)
    (should (seq-some (lambda (item)
                        (equal item '(:eval (logx-view--mode-line-commentary))))
                      mode-line-misc-info))
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record '(:seq 1 :ts 100.0 :lvl info :cat app :msg "a")))
      (insert (logx-view-render-record '(:seq 2 :ts 101.0 :lvl warn :cat sys :msg "b"))))
    (let ((commentary (logx-view--mode-line-commentary)))
      (should (string-match-p "struct|time 2 events" commentary)))
    (logx-view-set-format-jsonl)
    (logx-view-filter-level 'warn)
    (logx-view-filter-category "sys")
    (let ((commentary (logx-view--mode-line-commentary)))
      (should (string-match-p "jsonl|time 1/2" commentary))
      (should (string-match-p ">=warn" commentary))
      (should (string-match-p "cat:sys" commentary)))))

(defun test-logx-view--transient-keys (prefix)
  "Return all suffix key strings defined in transient PREFIX."
  (let ((queue (list (get prefix 'transient--layout)))
        (keys nil))
    (while queue
      (let ((node (pop queue)))
        (cond
         ((and (vectorp node) (not (byte-code-function-p node)))
          (setq queue (append (seq-into node 'list) queue)))
         ((and (consp node) (eq (car node) 'transient-suffix))
          (when-let* ((k (plist-get (cdr node) :key)))
            (push k keys)))
         ((consp node)
          (setq queue (append node queue))))))
    keys))

(defun test-logx-view--check-transient-keys (keys)
  "Assert KEYS are unique, prefix-free, and contain no uppercase letters."
  (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
  (dolist (k keys)
    (unless (equal k "TAB")
      (let ((case-fold-search nil))
        (should-not (string-match-p "[A-Z]" k))))
    (dolist (other keys)
      (unless (equal k other)
        (should-not (string-prefix-p (concat k " ") other))))))

(ert-deftest test-logx-view-menu-transient-and-bindings ()
  "Verify `logx-view-menu' is defined with unique, lowercase keys."
  (should (get 'logx-view-menu 'transient--layout))
  (should (eq (lookup-key logx-view-mode-map (kbd "?")) #'logx-view-menu))
  (should (eq (lookup-key logx-view-mode-map (kbd "m")) #'logx-view-menu))
  (should (eq (lookup-key logx-view-mode-map (kbd "v")) #'logx-view-cycle-format))
  (test-logx-view--check-transient-keys
   (test-logx-view--transient-keys 'logx-view-menu)))

(ert-deftest test-logx-view-expansion-menu-lowercase-keys ()
  "Verify `jsonl-view-expansion-menu' uses unique, lowercase keys."
  (should (get 'jsonl-view-expansion-menu 'transient--layout))
  (test-logx-view--check-transient-keys
   (test-logx-view--transient-keys 'jsonl-view-expansion-menu)))

(ert-deftest test-logx-view-structured-payload-renders-json ()
  "Verify structured `:data' payloads expand and render inline as JSON."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t))
      (insert (logx-view-render-record
               '(:seq 1 :ts 100.0 :lvl info :cat app :msg "evt"
                 :ok t :bad :false :tags [alpha beta]
                 :payload (:nested sym :count 3)))))
    (should (string-match-p "ok: true" (buffer-string)))
    (should (string-match-p "bad: false" (buffer-string)))
    (should (string-match-p "tags: \\[\"alpha\",\"beta\"\\]" (buffer-string)))
    (goto-char (point-min))
    (should (search-forward "▶" nil t))
    (goto-char (match-beginning 0))
    (let ((btn (button-at (point))))
      (should btn)
      (jsonl-view--toggle-disclosure-action btn))
    (should (string-match-p "\"nested\": \"sym\"" (buffer-string)))
    (should (string-match-p "\"count\": 3" (buffer-string)))))

(ert-deftest test-logx-view-show-logs-keyword-args ()
  "Verify `logx-show-logs' accepts :buffer-name, :buffer, and :sole-window."
  (save-window-excursion
    (let ((buf-name "*test-logx-show-kw*")
          (other-buf (generate-new-buffer "*test-logx-other*")))
      (unwind-protect
          (progn
            (switch-to-buffer other-buf)
            (split-window-below)
            (should (= (count-windows) 2))
            ;; :sole-window t displays in current window and removes splits
            (let ((buf (logx-show-logs :buffer-name buf-name :sole-window t)))
              (should (eq buf (get-buffer buf-name)))
              (should (eq (window-buffer (selected-window)) buf))
              (should (= (count-windows) 1)))
            ;; Interactive prefix arg sets :sole-window
            (switch-to-buffer other-buf)
            (split-window-below)
            (should (= (count-windows) 2))
            (let ((current-prefix-arg '(4)))
              (let ((buf (call-interactively #'logx-show-logs)))
                (should (eq (window-buffer (selected-window)) buf))
                (should (= (count-windows) 1)))))
        (when-let* ((b (get-buffer buf-name))) (kill-buffer b))
        (when-let* ((b (get-buffer "*logs*"))) (kill-buffer b))
        (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest test-logx-view-structured-payload-toggle-roundtrip ()
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t)
          (jsonl-view-truncate-length 10)
          (obj (make-hash-table :test #'equal)))
      (setf (map-elt obj "flag") :false)
      (insert (logx-view-render-record
               (list :seq 1 :ts 100.0 :lvl 'info :cat 'app :msg "evt"
                     :config obj :vector [long-name long-name]
                     :text "abcdefghijklmnop")))
      (let ((collapsed (buffer-substring-no-properties (point-min) (point-max))))
        (dolist (case '(("config:" . "\"flag\": false")
                        ("vector:" . "\"long-name\"")
                        ("text:" . "abcdefghijklmnop")))
          (goto-char (point-min))
          (search-forward (car case))
          (let ((button (next-button (point))))
            (should button)
            (jsonl-view--toggle-disclosure-action button)
            (should (string-match-p (regexp-quote (cdr case)) (buffer-string)))
            (goto-char (point-min))
            (search-forward (car case))
            (jsonl-view--toggle-disclosure-action (next-button (point)))
            (should (equal (buffer-string) collapsed))))))))

(ert-deftest test-logx-view-characterize-values-and-source-precedence ()
  "Characterize scalars, objects, fallback serialization, and source labels."
  (with-temp-buffer
    (logx-view-mode)
    (let ((inhibit-read-only t)
          (jsonl-view-truncate-length 12)
          (buf (generate-new-buffer " *logx-unsupported*")))
      (unwind-protect
          (progn
            (insert (logx-view-render-record
                     (list :seq 1 :ts 100.0 :lvl 'info :cat 'app :msg "scalars"
                           :flag-t t :flag-f :false :num 42 :sym 'foo
                           :short [1 2] :raw buf)))
            (let ((text (buffer-string)))
              (should (string-match-p "flag-t: true" text))
              (should (string-match-p "flag-f: false" text))
              (should (string-match-p "num: 42" text))
              (should (string-match-p "sym: \"foo\"" text))
              (should (string-match-p "short: \\[1,2\\]" text))
              (should (string-match-p "raw: \"#<buffer" text))))
        (kill-buffer buf))))
  ;; Source label precedence: file:line > file:fn > file > fn > [src].
  (let ((cases '(((:file "a.el" :line 7 :fn foo) . "a.el:7")
                 ((:file "a.el" :fn foo) . "a.el:foo")
                 ((:file "a.el") . "a.el")
                 ((:fn foo) . "foo")
                 ((:path "/tmp/b.el") . "b.el")
                 ((:line 0) . "[src]"))))
    (seq-do (lambda (pair)
              (with-temp-buffer
                (logx-view-mode)
                (let ((inhibit-read-only t))
                  (insert (logx-view-render-record
                           (list :seq 1 :ts 100.0 :lvl 'info :cat 'app
                                 :msg "m" :src (car pair))))
                  (should (string-match-p
                           (regexp-quote (cdr pair))
                           (buffer-string))))))
            cases)))

(provide 'test-logx-view)
;;; test-logx-view.el ends here
