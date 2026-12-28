;;; agenda-timing.el --- Time the A agenda, block by block -*- lexical-binding: t; -*-

;;; Commentary:

;; Seconds per block of the A agenda of myinit.org, for the first build and for
;; a redo (g).  Prints times and counts only, never the text of an item.
;;
;; In a running Emacs, on the real folder.  "cold" means that no org buffer is
;; open yet, so do this first after a restart:
;;
;;   M-: (progn (load "~/ArchConfigs/agenda-timing.el") (agenda-timing-print))
;;
;; On a generated folder, for one or more commits of myinit.org, from the root
;; of this repo:
;;
;;   emacs -Q --batch -l agenda-timing.el -f agenda-timing-compare 60834da HEAD
;;
;; "." stands for myinit.org as it is on disk.  Options, before the commits:
;;
;;   --all     every generated file is an agenda file; without it about a
;;             hundred are and the rest are notes, as in the real folder
;;   --crypt   put the folder on a gocryptfs mount, as the real one is
;;   --dated=N add a file of N closed items with an old date, as years of use
;;             leave behind; org looks at each of them again for every day shown
;;   --text    also print a hash of the agenda, to compare what is listed
;;
;; Each commit gets a fresh Emacs with a HOME of its own.  The folder comes from
;; the generator of ~/org-boxes; all names and texts in it are invented.

;;; Code:

(require 'cl-lib)
(require 'benchmark)
(require 'seq)

(defvar my/org-notes-dir)
(defvar my/shared-dir)
(defvar org-agenda-buffer-name)
(defvar org-agenda-files)
(declare-function org-agenda "org-agenda")
(declare-function org-agenda-redo "org-agenda")
(declare-function org-babel-tangle-file "ob-tangle")
(declare-function org-boxes-timing-generate "org-boxes-timing")

;;;; Timing, in any Emacs that has the config

(defconst agenda-timing--blocks
  '(my/agenda-ask-block org-todo-list org-tags-view org-agenda-list)
  "The functions that build a block.  One called by another is not a block.")

(defconst agenda-timing--parts
  '(my/org-agenda-files-refresh org-agenda-prepare-buffers my/inbox-line
    my/agenda-skip-partner-only file-in-directory-p org-agenda-finalize)
  "Functions to add up over a whole build.  They overlap the blocks.")

(defun agenda-timing--build (build)
  "Call BUILD and return (TOTAL BLOCKS PARTS GC), times in seconds.
BLOCKS and PARTS are lists of (NAME SECONDS CALLS)."
  (let ((blocks nil) (parts nil) (depth 0) (advice nil) (gc gc-elapsed) total)
    (unwind-protect
        (progn
          (dolist (name agenda-timing--parts)
            (when (fboundp name)
              (let* ((part (list name 0.0 0))
                     (running nil)
                     (f (lambda (old &rest args)
                          (if running (apply old args)
                            (setq running t)
                            (let ((start (float-time)))
                              (unwind-protect (apply old args)
                                (setq running nil)
                                (cl-incf (nth 1 part) (- (float-time) start))
                                (cl-incf (nth 2 part))))))))
                (push part parts)
                (push (cons name f) advice)
                (advice-add name :around f '((depth . -100))))))
          (dolist (name agenda-timing--blocks)
            (when (fboundp name)
              (let ((f (lambda (old &rest args)
                         (let ((start (float-time)))
                           (cl-incf depth)
                           (unwind-protect (apply old args)
                             (cl-decf depth)
                             (when (= depth 0)
                               (push (list name (- (float-time) start) 1)
                                     blocks)))))))
                (push (cons name f) advice)
                (advice-add name :around f '((depth . -100))))))
          (setq total (benchmark-elapse (funcall build))))
      (pcase-dolist (`(,name . ,f) advice) (advice-remove name f)))
    (list total (nreverse blocks) (nreverse parts) (- gc-elapsed gc))))

(defun agenda-timing--org-buffers ()
  "How many org buffers are open."
  (seq-count (lambda (b) (eq (buffer-local-value 'major-mode b) 'org-mode))
             (buffer-list)))

(defun agenda-timing--report ()
  "Build A, redo it twice, and return the times as text."
  (let* ((open (agenda-timing--org-buffers))
         (first (agenda-timing--build (lambda () (org-agenda nil "A"))))
         (redo (lambda ()
                 (agenda-timing--build
                  (lambda ()
                    (with-current-buffer org-agenda-buffer-name
                      (org-agenda-redo))))))
         (runs (list first (funcall redo) (funcall redo)))
         (row (lambda (name values)
                (concat (format "%-32s" name)
                        (mapconcat (lambda (v) (format "%9.3f" v)) values "")
                        "\n"))))
    (concat
     (format "%d agenda files; %d org buffers open before the first build\n"
             (length org-agenda-files) open)
     (format "%-32s%9s%9s%9s\n" "seconds" (if (= open 0) "cold" "first")
             "redo" "redo")
     (funcall row "whole agenda" (mapcar #'car runs))
     (let ((n -1))
       (mapconcat (lambda (block)
                    (cl-incf n)
                    (funcall row (format "block %d %s" (1+ n) (car block))
                             (mapcar (lambda (run) (or (nth 1 (nth n (nth 1 run))) 0))
                                     runs)))
                  (nth 1 first) ""))
     "of which, over the whole build (these overlap)\n"
     (let ((n -1))
       (mapconcat (lambda (part)
                    (cl-incf n)
                    (funcall row (format "%s x%d" (car part) (nth 2 part))
                             (mapcar (lambda (run) (nth 1 (nth n (nth 2 run))))
                                     runs)))
                  (nth 2 first) ""))
     (funcall row "garbage collection" (mapcar (lambda (run) (nth 3 run)) runs)))))

(defun agenda-timing-print ()
  "Show the seconds per block of the A agenda, first build and redo."
  (let ((text (agenda-timing--report)))
    (if noninteractive (princ text)
      (with-current-buffer (get-buffer-create "*agenda timing*")
        (erase-buffer)
        (insert text)
        (pop-to-buffer (current-buffer))))
    nil))

;;;; A generated folder, and an Emacs for each commit

(defconst agenda-timing--script (or load-file-name buffer-file-name))

(defun agenda-timing--generate (org all dated)
  "Fill the folder ORG.  With ALL every file is an agenda file.
DATED is how many closed items with an old date to add."
  (add-to-list 'load-path (expand-file-name "~/org-boxes"))
  (load (expand-file-name "~/org-boxes/test/org-boxes-timing.el") nil t)
  (org-boxes-timing-generate org)
  (let ((notes (expand-file-name "notes" org)))
    (make-directory notes t)
    (unless all
      (dolist (n (number-sequence 1 29))
        (let ((area (format "area-%02d" n)))
          (rename-file (expand-file-name area org)
                       (expand-file-name area notes)))))
    ;; the generator writes no dates, and the shared folder has to be there
    (make-directory (expand-file-name "iljline" org) t)
    (with-temp-file (expand-file-name "past.org" org)
      (dotimes (n dated)
        (insert (format "* DONE Past thing %d\n%s: <2024-%02d-%02d>\n" n
                        (aref ["SCHEDULED" "DEADLINE"] (% n 2))
                        (1+ (% n 12)) (1+ (% n 28))))))
    (with-temp-file (expand-file-name "iljline/shared.org" org)
      (dotimes (n 200)
        (insert (format "* TODO Shared thing %d%s\n" n
                        (aref ["" " :line:" " :ilja:" " :Line:"] (% n 4))))
        (when (= 0 (% n 5))
          (insert (format-time-string
                   (if (= 0 (% n 2)) "DEADLINE: <%Y-%m-%d %a>\n"
                     "SCHEDULED: <%Y-%m-%d %a>\n")
                   (time-add nil (days-to-time (- (% n 30) 8))))))
        (when (= 0 (% n 9))
          (insert (format "* TODO [#A] Important thing %d\n* WAIT Parcel %d\n"
                          n n)))))))

(defun agenda-timing--run (home args &optional output)
  "Run Emacs with ARGS and HOME, its output to OUTPUT or to standard output."
  (let ((process-environment (cons (concat "HOME=" home) process-environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process
                           (expand-file-name invocation-name invocation-directory)
                           nil (list t (or output nil)) nil "-Q" "--batch" args)))
        (princ (buffer-string))
        (unless (equal status 0) (error "Emacs ended with %s" status))))))

(defun agenda-timing--mount (home)
  "Put HOME/org on a new gocryptfs mount, with an invented password."
  (let ((cipher (expand-file-name ".org" home))
        (plain (expand-file-name "org" home)))
    (make-directory cipher t)
    (make-directory plain t)
    (dolist (args (list (list "-q" "-init" "-extpass" "echo invented" cipher)
                        (list "-q" "-extpass" "echo invented" cipher plain)))
      (unless (equal 0 (apply #'call-process "gocryptfs" nil nil nil args))
        (error "gocryptfs failed")))))

(defun agenda-timing-compare ()
  "Time the A agenda at each commit named on the command line."
  (let* ((args (prog1 command-line-args-left (setq command-line-args-left nil)))
         (options (seq-filter (lambda (a) (string-prefix-p "--" a)) args))
         (commits (seq-difference args options))
         (home (file-truename (make-temp-file "agenda-timing-" t)))
         (org (expand-file-name "org" home))
         (repo (file-name-directory agenda-timing--script))
         (crypt (member "--crypt" options)))
    (unwind-protect
        (progn
          (make-symbolic-link (expand-file-name "~/org-boxes")
                              (expand-file-name "org-boxes" home))
          (if crypt (agenda-timing--mount home) (make-directory org))
          (agenda-timing--generate
           org (member "--all" options)
           (let ((dated (seq-find (lambda (o) (string-prefix-p "--dated=" o))
                                  options)))
             (if dated (string-to-number (substring dated 8)) 0)))
          (dolist (commit commits)
            (let ((config (expand-file-name "myinit.org" home))
                  (default-directory repo))
              (if (equal commit ".")
                  (copy-file "myinit.org" config t)
                (with-temp-file config
                  (unless (equal 0 (call-process "git" nil t nil "show"
                                                 (concat commit ":myinit.org")))
                    (error "No myinit.org at %s" commit))))
              (princ (format "\n== %s %s\n" commit (string-join options " ")))
              (agenda-timing--run
               home (append (list "-l" agenda-timing--script
                                  "-f" "agenda-timing--child")
                            (and (member "--text" options) '("--text")))))))
      (when crypt
        (call-process "fusermount3" nil nil nil "-u" org))
      ;; a failed unmount leaves files here, all of them generated
      (delete-directory home t))))

(defun agenda-timing--load-config ()
  "Evaluate what ~/myinit.org says about org, org-boxes and the agenda.
That is its variables, its functions, and the `use-package' forms of org and
org-boxes, without what needs other files or packages."
  (require 'org)
  (require 'org-agenda)
  (require 'use-package)
  (let* ((org-confirm-babel-evaluate nil)
         (el (expand-file-name "tangled.el" "~"))
         (forms nil))
    (let ((inhibit-message t))
      (org-babel-tangle-file (expand-file-name "~/myinit.org") el "emacs-lisp"))
    (with-temp-buffer
      (insert-file-contents el)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil)))
    (dolist (form (nreverse forms))
      (pcase form
        (`(,(or 'defvar 'defun 'defconst) . ,_) (eval form t))
        (`(use-package org-boxes . ,_) (eval form t))
        (`(use-package org . ,_)
         (eval (agenda-timing--without-meals form) t))))))

(defun agenda-timing--without-meals (form)
  "The `use-package' FORM without the lines that load eetsysteem.org."
  (seq-remove (lambda (part)
                (and (consp part)
                     (or (equal (car part) 'org-babel-load-file)
                         (equal (car part) 'org-babel-do-load-languages)
                         (string-match-p "eet-" (format "%S" part)))
                     (not (string-match-p "org-agenda-custom-commands\\|org-capture-templates"
                                          (format "%S" part)))))
              form))

(defun agenda-timing--child ()
  "Load the config of this HOME and print the times."
  (let ((text (member "--text" command-line-args-left)))
    (setq command-line-args-left nil)
    (agenda-timing--load-config)
    (setq gc-cons-threshold 16777216 gc-cons-percentage 0.1) ; as the config ends
    (agenda-timing-print)
    (when text
      (with-current-buffer org-agenda-buffer-name
        (princ (format "text of the agenda: %d lines, %s\n"
                       (count-lines (point-min) (point-max))
                       (md5 (buffer-substring-no-properties
                             (point-min) (point-max)))))))))

(provide 'agenda-timing)
;;; agenda-timing.el ends here
