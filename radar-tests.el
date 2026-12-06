;;; radar-tests.el --- Radar export checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-personal-site)

(defun org-personal-site-test--radar-export (source)
  "Export Org SOURCE through the radar preparation function."
  (let ((org-export-before-processing-functions
         '(org-personal-site--prepare-radar)))
    (org-export-string-as source 'html t)))

(ert-deftest org-personal-site-radar-links-and-source-preservation ()
  (with-temp-buffer
    (org-mode)
    (insert "#+RADAR: t\n* Using\n** Tool & test\n:PROPERTIES:\n:RADAR_RING: using\n:CUSTOM_ID: tool\n:END:\nA personal note.\n")
    (let* ((source (buffer-string))
           (org-export-before-processing-functions
            '(org-personal-site--prepare-radar))
           (html (org-export-as 'html nil nil t)))
      (should (equal source (buffer-string)))
      (should (string-match-p "href=\"#tool\"" html))
      (should (string-match-p "id=\"tool\"" html))
      (should (string-match-p "01 · Tool &amp; test" html))
      (should (string-match-p "A personal note" html))
      (should-not (string-match-p "<script" html)))))

(ert-deftest org-personal-site-radar-thoughtworks-states ()
  (let ((html (org-personal-site-test--radar-export
               (concat "#+RADAR: t\n#+TODO: ADOPT TRIAL ASSESS | CAUTION\n"
                       "* ADOPT One\n* TRIAL Two\n* ASSESS Three\n* CAUTION Four\n"))))
    (cl-loop for label in '("Adopt" "Trial" "Assess" "Caution")
             for title in '("One" "Two" "Three" "Four")
             for number from 1
             do (should (string-match-p
                         (format "aria-label=\"%d: %s — %s\"" number title label) html)))))

(ert-deftest org-personal-site-radar-empty-and-opt-in ()
  (should (string-match-p "No entries yet" (org-personal-site-test--radar-export
                                           "#+RADAR: t\n* Using\n")))
  (should-not (string-match-p "<svg" (org-personal-site-test--radar-export
                                     "* Ordinary page\nText.\n"))))

(ert-deftest org-personal-site-radar-invalid-ring-and-duplicate-anchor ()
  (should-error
   (org-personal-site-test--radar-export
    "#+RADAR: t\n* Tool\n:PROPERTIES:\n:RADAR_RING: typo\n:END:\n")
   :type 'user-error)
  (should-error
   (org-personal-site-test--radar-export
    (concat "#+RADAR: t\n"
            "* One\n:PROPERTIES:\n:RADAR_RING: using\n:CUSTOM_ID: same\n:END:\n"
            "* Two\n:PROPERTIES:\n:RADAR_RING: trying\n:CUSTOM_ID: same\n:END:\n"))
   :type 'user-error))

(ert-deftest org-personal-site-radar-section-id-collision ()
  (should-error
   (org-personal-site-test--radar-export
    (concat "#+RADAR: t\n* Using\n:PROPERTIES:\n:CUSTOM_ID: using\n:END:\n"
            "** Tool\n:PROPERTIES:\n:RADAR_RING: using\n:CUSTOM_ID: using\n:END:\n"))
   :type 'user-error))

(ert-deftest org-personal-site-radar-crowding ()
  (should-error
   (org-personal-site--radar-svg
    (mapcar (lambda (n) (list "using" "Tool" (format "tool-%d" n) n))
            (number-sequence 1 12)))
   :type 'user-error))

(ert-deftest org-personal-site-radar-stable-numbers-across-rings ()
  (let ((html (org-personal-site-test--radar-export
               (concat "#+RADAR: t\n"
                       "* One\n:PROPERTIES:\n:RADAR_RING: watching\n:END:\n"
                       "* Two\n:PROPERTIES:\n:RADAR_RING: using\n:END:\n"))))
    (should (string-match-p "href=\"#radar-entry-1\" aria-label=\"1: One" html))
    (should (string-match-p "href=\"#radar-entry-2\" aria-label=\"2: Two" html))
    (should (string-match-p "id=\"radar-entry-1\"" html))
    (should (string-match-p "id=\"radar-entry-2\"" html))))

(ert-deftest org-personal-site-radar-native-states-and-history ()
  (let ((html (org-personal-site-test--radar-export
               (concat "#+RADAR: t\n"
                       "#+TODO: USING(u@) TRYING(t@) WATCHING(w@) | STEPPING_BACK(s@)\n"
                       "#+OPTIONS: todo:nil d:(\"LOGBOOK\")\n"
                       "#+STARTUP: logdrawer\n"
                       "* TRYING Tool\n:PROPERTIES:\n:RADAR_RING: watching\n:END:\n"
                       "A [[https://example.com][linked description]].\n"
                       ":LOGBOOK:\n- Note taken on [2026-11-25 Wed] \\\\\n  Added to Trying.\n:END:\n"))))
    (should (string-match-p "aria-label=\"1: Tool — Trial\"" html))
    (should (string-match-p "01 · Tool" html))
    (should-not (string-match-p "class=\"todo" html))
    (should (string-match-p "Added to Trying" html))
    (should (string-match-p "<details class=\"radar-history\"><summary>History</summary>" html))
    (should (string-match-p "aria-label=\"Radar entries\"" html))
    (should (string-match-p "href=\"https://example.com\"" html))))

(defmacro org-personal-site-test--with-radar-site (&rest body)
  "Run BODY against a temporary site containing a live radar."
  (declare (indent 0))
  `(let* ((org-personal-site-source-dir (make-temp-file "radar-site-" t))
          (content (expand-file-name "content" org-personal-site-source-dir))
          (live (expand-file-name "radar.org" content))
          (source (concat "#+TITLE: Tech radar\n#+RADAR: t\n"
                          "* Tool\n:PROPERTIES:\n:RADAR_RING: using\n"
                          ":CUSTOM_ID: tool\n:END:\nA personal note.\n"
                          ":LOGBOOK:\n- Added to Using.\n:END:\n")))
     (unwind-protect
         (progn
           (make-directory content)
           (write-region source nil live nil 'silent)
           ,@body)
       (delete-directory org-personal-site-source-dir t))))

(ert-deftest org-personal-site-radar-quarterly-snapshots ()
  (org-personal-site-test--with-radar-site
    (should-error (org-personal-site-snapshot-radar "2026-Q5") :type 'user-error)
    (should (string-match-p "No snapshots yet" (org-personal-site--radar-archive-index)))
    (let* ((first (org-personal-site-snapshot-radar "2026-Q4"))
           (frozen (with-temp-buffer (insert-file-contents first) (buffer-string))))
      (should (string-match-p "radar-2026-q4.org$" first))
      (should (string-match-p (regexp-quote "#+TITLE: Tech radar — Q4 2026") frozen))
      (should (string-match-p "Snapshot captured on" frozen))
      (should (string-match-p ":CUSTOM_ID: tool" frozen))
      (should (string-match-p ":LOGBOOK:" frozen))
      (should (equal source (with-temp-buffer (insert-file-contents live) (buffer-string))))
      (should-error (org-personal-site-snapshot-radar "2026-Q4") :type 'user-error)
      (should-error (org-personal-site-snapshot-radar "2027-Q1") :type 'user-error)
      (write-region (concat source "\nAn updated opinion.\n") nil live nil 'silent)
      (org-personal-site-snapshot-radar "2027-Q1")
      (should (equal frozen (with-temp-buffer (insert-file-contents first) (buffer-string))))
      (let* ((index (org-personal-site--radar-archive-index))
             (html (org-personal-site-test--radar-export
                    "#+OPTIONS: num:nil toc:nil\n#+RADAR_ARCHIVE_INDEX: t\n")))
        (should (< (string-match "2027" index) (string-match "2026" index)))
        (should (string-match-p "href=\"radar-2027-q1.html\"" html))
        (should (string-match-p "href=\"radar-2026-q4.html\"" html))))))

(ert-deftest org-personal-site-radar-snapshot-requires-saved-source ()
  (org-personal-site-test--with-radar-site
    (let ((buffer (find-file-noselect live)))
      (unwind-protect
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "Unsaved edits.")
            (should-error (org-personal-site-snapshot-radar "2026-Q4") :type 'user-error)
            (should-not (org-personal-site--radar-archive-files)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest org-personal-site-page-landmarks-and-local-fonts ()
  (org-personal-site-test--with-radar-site
    (let* ((org-personal-site-output-dir (expand-file-name "output" org-personal-site-source-dir))
           (org-publish-timestamp-directory (expand-file-name "timestamps/" org-personal-site-source-dir))
           (styles (expand-file-name "links" content)))
      (make-directory styles)
      (write-region "#+TITLE: Home\n\nA short introduction.\n" nil
                    (expand-file-name "index.org" content) nil 'silent)
      (write-region "/* local fonts */" nil (expand-file-name "fonts.css" styles) nil 'silent)
      (write-region "/* site theme */" nil (expand-file-name "site.css" styles) nil 'silent)
      (let ((org-publish-project-alist (org-personal-site--build-publish-config)))
        (org-publish-project "pages" t))
      (let ((html (with-temp-buffer
                    (insert-file-contents (expand-file-name "index.html" org-personal-site-output-dir))
                    (buffer-string))))
        (should (= 1 (with-temp-buffer (insert html) (how-many "<body>" (point-min) (point-max)))))
        (should (= 1 (with-temp-buffer (insert html) (how-many "id=\"preamble\"" (point-min) (point-max)))))
        (should (= 1 (with-temp-buffer (insert html) (how-many "<main " (point-min) (point-max)))))
        (should (string-match-p "href=\"/links/fonts.css\"" html))
        (should (string-match-p "href=\"/links/site.css\"" html))
        (should-not (string-match-p "fonts.googleapis.com\\|cdnjs.cloudflare.com" html))
        (should (string-match-p "aria-current=\"page\"" html))
        (should (string-match-p "Skip to content" html))))))

;;; radar-tests.el ends here
