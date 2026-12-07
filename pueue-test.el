;;; pueue-test.el --- Tests for pueue                -*- lexical-binding: t; -*-

;; Copyright (C) 2022  Valeriy Litkovskyy

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; + Write tests https://github.com/DarwinAwardWinner/with-simulated-input
;;   Unit tests with buttercup (mock function for pueue--status)
;;   Integration with ecukes (should support real pueue process)
;; + Add CI https://sachachua.com/blog/2022/01/coverage-reporting-in-emacs-with-buttercup-undercover-coverage-and-a-makefile/

;;; Code:

(require 'buttercup)
(require 'pueue)

(defun pueue-test-status ()
  "Return fake pueue status."
  '(("tasks" . (("12" . (("id" . 12)
                         ("command" . "some big command")
                         ("label" . nil)
                         ("path" . "/some/path")
                         ("status" . "Running")
                         ("start" . "2022-08-11T15:17:12")
                         ("end" . "2022-08-11T17:17:12")
                         ("group" . "Cool")
                         ("enqueue_at" . "2022-08-11T13:17:12")
                         ("dependencies" . [])
                         ("prev_status" . "Queued")
                         ("original_command" . "foo bohr")
                         ("envs" . (("2hello" . "world") ("1baz" . "bar")))))))))

(describe "Marked ids"
  :var ((pueue--marked-ids nil))

  (before-each
    (setq pueue--marked-ids nil))

  (it "are correctly added"
    (let ((ids '(1 2 3)))
      (dolist (id ids)
        (pueue--marked-ids-add id))
      (expect pueue--marked-ids :to-have-same-items-as ids)))

  (it "are correctly removed"
    (let ((ids '(1 2 3)))
      (setq pueue--marked-ids ids)
      (dolist (id (cdr ids))
        (pueue--marked-ids-remove id))
      (expect pueue--marked-ids :to-have-same-items-as (list (car ids)))))

  (it "with marking action"
    (let ((id 1) (tag "M"))
      (spy-on 'tabulated-list-get-id :and-return-value id)
      (spy-on 'tabulated-list-put-tag)
      (pueue--marking-action (lambda (i) (expect i :to-equal id)) tag)
      (expect 'tabulated-list-put-tag :to-have-been-called-with tag t)))

  (it "with no task at point"
    (spy-on 'tabulated-list-get-id)
    (spy-on 'tabulated-list-put-tag)
    (expect
     (pueue--marking-action (lambda (_) (error "Should not be called")) "M")
     :to-throw 'user-error '("No task at point"))
    (expect 'tabulated-list-put-tag :not :to-have-been-called)))

(describe "Compare tasks"
  :var ((a (list 1))
        (b (list 2)))
  (it "with id comparator function"
    (expect (pueue--compare-ids a b) :to-be-truthy)
    (expect (pueue--compare-ids b a) :not :to-be-truthy)))

(xdescribe "Pueue status"
  (it "contains correct status"
    (error "TODO")))

(describe "Task timestamp"
  (it "is correctly formatted as HH:MM"
    (expect (pueue--extract-hm "2022-08-11T15:17:12.623621429+02:00") :to-equal "15:17"))

  (it "formatting of anything else returns empty string"
    (expect (pueue--extract-hm "garbage") :to-equal "")
    (expect (pueue--extract-hm :anything-else) :to-equal "")))

(describe "Task status"
  (it "is correctly formatted"
    (expect (pueue--format-status "Status") :to-equal "Status")
    (expect (pueue--format-status '(("Done" . "Success")))
            :to-equal (propertize "Done" 'face 'pueue-status-success))
    (expect (pueue--format-status '(("Done" . "Error")))
            :to-equal (propertize "Done" 'face 'pueue-status-error))
    (expect (pueue--format-status '(("Something" . :dont-care)))
            :to-equal "Something"))

  (it "formatting of anything else returns empty string"
    (expect (pueue--format-status :not-string) :to-equal "")
    (expect (pueue--format-status '((:invalid . :map))) :to-equal "")))

(describe "Tabulated list"
  :var ((pueue--marked-ids nil)
        (tabulated-list-entries nil))

  (before-each
    (spy-on 'pueue--status :and-call-fake #'pueue-test-status))

  (after-each
    (setq pueue--marked-ids nil
          tabulated-list-entries nil))

  (it "entry is made correctly from task"
    (expect (pueue--make-entry
             (seq-first (map-values (map-elt (pueue--status) "tasks"))))
            :to-equal '(12 ["12" "Running" "15:17" "17:17"
                            "Cool" "" "some big command"])))

  (it "entries are assigned correctly from status"
    (pueue--refresh)
    (expect tabulated-list-entries
            :to-equal '((12 ["12" "Running" "15:17" "17:17"
                             "Cool" "" "some big command"]))))

  (it "entry is correctly printed"
    (with-temp-buffer
      (let ((pueue-buffer-name (current-buffer)))
        (pueue))
      (expect
       (buffer-substring-no-properties (point-min) (point-max))
       :to-equal
       "  12    Running   15:17  17:17  Cool            some big command\n")))

  (it "entry is correctly marked"
    (with-temp-buffer
      (let ((pueue-buffer-name (current-buffer)))
        (pueue)
        (goto-char (point-min))
        (pueue-mark))
      (expect pueue--marked-ids :to-contain 12)
      (expect
       (buffer-substring-no-properties (point-min) (point-max))
       :to-equal
       "* 12    Running   15:17  17:17  Cool            some big command\n")))

  (it "entry is correctly unmarked"
    (with-temp-buffer
      (let ((pueue-buffer-name (current-buffer)))
        (pueue)
        (goto-char (point-min))
        (pueue-mark)
        (forward-line -1)
        (pueue-unmark))
      (expect pueue--marked-ids :to-equal nil)
      (expect
       (buffer-substring-no-properties (point-min) (point-max))
       :to-equal
       "  12    Running   15:17  17:17  Cool            some big command\n")))

  (it "entries are correctly unmarked"
    (with-temp-buffer
      (let ((pueue-buffer-name (current-buffer)))
        (pueue)
        (goto-char (point-min))
        (pueue-mark)
        (forward-line -1)
        (pueue-unmark-all))
      (expect pueue--marked-ids :to-equal nil)
      (expect
       (buffer-substring-no-properties (point-min) (point-max))
       :to-equal
       "  12    Running   15:17  17:17  Cool            some big command\n")))

  (it "entries marks are correctly toggled"
    (with-temp-buffer
      (let ((pueue-buffer-name (current-buffer)))
        (pueue)
        (pueue-toggle-marks))
      (expect pueue--marked-ids :to-contain 12)
      (expect
       (buffer-substring-no-properties (point-min) (point-max))
       :to-equal
       "* 12    Running   15:17  17:17  Cool            some big command\n"))))

(describe "Draw"
  (it "numbers correctly"
    (with-temp-buffer
      (pueue-info--draw-number 12)
      (expect (buffer-string) :to-equal " 12")))

  (it "strings correctly"
    (with-temp-buffer
      (pueue-info--draw-status nil)
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-status "123")
      (expect (buffer-string) :to-equal " 123")))

  (it "time correctly"
    (with-temp-buffer
      (pueue-info--draw-time nil)
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-time "2022-08-11T15:17:12.623621429+02:00")
      (expect (buffer-string) :to-equal " 2022-08-11 15:17:12")))

  (it "task result correctly"
    (with-temp-buffer
      (pueue-info--draw-result :garbage)
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-result '(("Garbage" . "result")))
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-result "Some result")
      (expect (buffer-string) :to-equal " Some result"))

    (with-temp-buffer
      (pueue-info--draw-result '(("Failed" . 123)))
      (expect (buffer-string) :to-equal " Failed 123"))

    (with-temp-buffer
      (pueue-info--draw-result '(("FailedToSpawn" . "reason")))
      (expect (buffer-string) :to-equal " FailedToSpawn reason")))

  (it "task status correctly"
    (with-temp-buffer
      (pueue-info--draw-status :garbage)
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-status '(("Garbage" . "result")))
      (expect (buffer-string) :to-equal "")
      (pueue-info--draw-status "Some result")
      (expect (buffer-string) :to-equal " Some result"))

    (with-temp-buffer
      (pueue-info--draw-status '(("Done" . "Some result")))
      (expect (buffer-string) :to-equal " Done Some result"))

    (with-temp-buffer
      (pueue-info--draw-status '(("Stashed" . (("enqueue_at" . "2022-08-11T15:17:12.623621429+02:00")))))
      (expect (buffer-string) :to-equal " Stashed 2022-08-11 15:17:12")))

  (it "dependencies correctly"
      (with-temp-buffer
        (pueue-info--draw-dependencies nil)
        (expect (buffer-string) :to-equal "")
        (pueue-info--draw-dependencies [1 2 3])
        (expect (buffer-substring-no-properties (point-min) (point-max)) :to-equal " 1 2 3")))

  (it "envs correctly"
      (with-temp-buffer
        (pueue-info--draw-envs nil)
        (expect (buffer-string) :to-equal "\n")
        (pueue-info--draw-envs '(("2hello" . "world") ("1foo" . "bar")))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "\n\n  1foo=bar\n  2hello=world\n")))

  (it "task correctly"
      (spy-on 'pueue--status :and-call-fake #'pueue-test-status)
      (with-temp-buffer
        (pueue-info--draw 12)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "ID: 12
Command: some big command
Label:
Path: /some/path
Status: Running
Start: 2022-08-11 15:17:12
End: 2022-08-11 17:17:12
Group: Cool
Enqueue at: 2022-08-11 13:17:12
Dependencies:
Previous status: Queued
Original command: foo bohr
Environment variables:
  1baz=bar
  2hello=world

"))))

(provide 'pueue-test)
;;; pueue-test.el ends here
