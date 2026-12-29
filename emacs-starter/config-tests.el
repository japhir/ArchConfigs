;;; config-tests.el --- tests of config.org  -*- lexical-binding: t -*-

;; Not part of the starter itself: `my/starter-files' leaves it out, so it
;; never reaches her machine.  Run from the repo root; the init directory is a
;; scratch one, kept between runs so the packages are downloaded once:
;;
;;   emacs --batch --init-directory /tmp/starter-test/.emacs.d \
;;     -l emacs-starter/config-tests.el -f ert-run-tests-batch-and-exit
;;
;; It loads the whole config on a throwaway home, for an invented household:
;; Robin, whose Emacs this is, and Sam.

(require 'ert)
(require 'org)

(when (file-equal-p user-emacs-directory (expand-file-name "~/.emacs.d/"))
  (error "Give a scratch --init-directory; this one is your own"))

(defvar my/me "robin")
(defvar my/partner "sam")

(defvar my/test-home (make-temp-file "starter-test" t)
  "The throwaway home: the config finds its Nextcloud folder here.")
(add-hook 'kill-emacs-hook (lambda () (delete-directory my/test-home t)))
(setenv "USERPROFILE" nil)
(setenv "HOME" my/test-home)
;; Emacs starts in a folder written with "~", which now means another place
(setq default-directory (file-name-as-directory my/test-home))
(dolist (dir '("iljline" "line"))
  (make-directory (expand-file-name (concat "Nextcloud/" dir) my/test-home) t))

(let ((config (expand-file-name "config.org" my/test-home)))
  (copy-file (expand-file-name "config.org" (file-name-directory load-file-name))
             config)
  (org-babel-load-file config))

(defun my/test-agenda (key shared personal then)
  "Open agenda KEY on the texts SHARED and PERSONAL, and call THEN in it.
Each text is the one file of that folder."
  (let ((files `((,(expand-file-name "list.org" my/shared-dir) . ,shared)
                 (,(expand-file-name "own.org" my/personal-dir) . ,personal))))
    (unwind-protect
        (save-window-excursion
          (dolist (file files)
            (write-region (cdr file) nil (car file) nil 'silent))
          (org-agenda nil key)
          (with-current-buffer org-agenda-buffer-name
            (funcall then)))
      (dolist (file files)
        (when-let* ((buffer (find-buffer-visiting (car file))))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file (car file))))))

(defun my/test-headers ()
  "The headers of the blocks in the current agenda, in order."
  (seq-filter (lambda (line)
                (member line '("Asks for me" "Today" "Habits" "Next actions"
                               "Waiting for")))
              (split-string (buffer-substring-no-properties
                             (point-min) (point-max))
                            "\n")))

(defun my/test-block (header)
  "The items under HEADER in the current agenda, or `absent' without HEADER."
  (save-excursion
    (goto-char (point-min))
    (if (not (re-search-forward (format "^%s\n" (regexp-quote header)) nil t))
        'absent
      (let (items)
        (while (looking-at " +\\(?:list\\|own\\): +\\(.*?\\)\\(?: +:.*:\\)?\n")
          (push (match-string-no-properties 1) items)
          (goto-char (match-end 0)))
        (nreverse items)))))

;;; States

(defun my/test-after-key (command key heading)
  "HEADING, a line of text, after COMMAND is answered with KEY; the whole entry."
  (with-temp-buffer
    (insert heading "\n")
    (org-mode)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'read-char-exclusive) (lambda (&rest _) key)))
      (call-interactively command))
    ;; the note with the time is added after the command, by a hook
    (run-hooks 'post-command-hook)
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest my/states/a-key-makes-it-an-ask-and-logs-when ()
  (let ((entry (my/test-after-key #'org-todo ?a "* TODO Which paint?")))
    (should (string-prefix-p "* ASK Which paint?" entry))
    (should (string-match-p "State \"ASK\" +from \"TODO\" +\\[" entry))))

(ert-deftest my/states/each-has-its-own-key ()
  (with-temp-buffer
    (org-mode)
    (let ((keys (delq nil (mapcar #'cdr (seq-filter (lambda (entry) (stringp (car entry)))
                                                    org-todo-key-alist)))))
      (should (= (length keys) (length org-todo-keywords-1)))
      (should (equal keys (seq-uniq keys))))))

(ert-deftest my/states/all-but-todo-have-a-colour ()
  (with-temp-buffer
    (org-mode)
    (should (equal (seq-difference org-todo-keywords-1 (mapcar #'car my/todo-faces))
                   '("TODO"))))
  (dolist (face (mapcar #'cdr my/todo-faces))
    (should (facep face))))

;;; The day views

(ert-deftest my/day/without-asks-it-is-as-it-was ()
  (dolist (key '("d" "A"))
    (my/test-agenda
     key "* NEXT Shed\n* WAIT Parcel\n" "* WAIT Dentist\n"
     (lambda ()
       (should (equal (my/test-headers) '("Today" "Next actions" "Waiting for")))
       (should (string-prefix-p "Today\n" (buffer-string)))
       (should (equal (my/test-block "Next actions") '("NEXT Shed")))
       (should (equal (my/test-block "Waiting for") '("WAIT Parcel" "WAIT Dentist")))))))

(provide 'config-tests)
;;; config-tests.el ends here
