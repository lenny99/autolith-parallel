(defpackage #:parallel-test
  (:use #:cl)
  (:export #:run-tests))

(in-package #:parallel-test)

;;;; -- Harness --

(defvar *checks* 0
  "The count of checks that ran.")

(defvar *failures* 0
  "The count of checks that failed.")

(defun check (label value expected)
  "Count LABEL as one check and report a mismatch with EXPECTED."
  (incf *checks*)
  (unless (equal value expected)
    (incf *failures*)
    (format t "~&FAIL ~A~%  expected: ~S~%  actual:   ~S~%"
            label expected value)))

(defun check-true (label value)
  "Count LABEL as one check and report a false value."
  (incf *checks*)
  (unless value
    (incf *failures*)
    (format t "~&FAIL ~A~%" label)))

(defun check-error (label function)
  "Count LABEL as one check and report when FUNCTION does not signal."
  (incf *checks*)
  (handler-case
      (progn
        (funcall function)
        (incf *failures*)
        (format t "~&FAIL ~A: no error~%" label))
    (error ()
      nil)))

(defun url-arguments (&rest urls)
  "Return argument table that holds URLS as newline-separated text."
  (let ((arguments (make-hash-table :test #'equal)))
    (setf (gethash "urls" arguments)
          (format nil "~{~A~%~}" urls))
    arguments))

(defun search-arguments (&rest keys-and-values)
  "Return an argument table that holds KEYS-AND-VALUES."
  (let ((arguments (make-hash-table :test #'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key arguments) value))
    arguments))

;;;; -- Cases --

(defun test-lines ()
  (check "split lines trim"
         (parallel-lode::parallel--split-lines
              (format nil " https://a.example~%  https://b.example  ~%"))
         '("https://a.example" "https://b.example"))
  (check "split lines empty"
         (parallel-lode::parallel--split-lines "

")
         '()))

(defun test-urls ()
  (check-true "http url"
              (parallel-lode::parallel--web-url-p "http://example.com"))
  (check-true "https url"
              (parallel-lode::parallel--web-url-p "https://example.com"))
  (check-true "upper https url"
              (parallel-lode::parallel--web-url-p "HTTPS://example.com"))
  (check "ftp url"
         (parallel-lode::parallel--web-url-p "ftp://example.com")
         nil)
  (check "bare host"
         (parallel-lode::parallel--web-url-p "example.com")
         nil)
  (check "url list"
         (parallel-lode::parallel--urls
          (url-arguments "https://a.example" "https://b.example"))
         '("https://a.example" "https://b.example"))
  (check-error "empty url list"
               (lambda ()
                 (parallel-lode::parallel--urls (make-hash-table :test #'equal))))
  (check-error "ftp url list"
               (lambda ()
                 (parallel-lode::parallel--urls
                  (url-arguments "ftp://a.example"))))
  (check-error "url count"
               (lambda ()
                 (parallel-lode::parallel--urls
                  (apply #'url-arguments
                         (loop for index below 17
                               collect (format nil "https://~D.example" index)))))))

(defun test-integer ()
  (check "default limit"
         (parallel-lode::parallel--bounded-integer
          (make-hash-table :test #'equal) "max-characters" 3000 200 12000)
         3000)
  (let ((arguments (make-hash-table :test #'equal)))
    (setf (gethash "concurrency" arguments) 99)
    (check "clamp high"
           (parallel-lode::parallel--bounded-integer
            arguments "concurrency" 4 1 8)
           8))
  (let ((arguments (make-hash-table :test #'equal)))
    (setf (gethash "concurrency" arguments) 0)
    (check "clamp low"
           (parallel-lode::parallel--bounded-integer
            arguments "concurrency" 4 1 8)
           1))
  (let ((arguments (make-hash-table :test #'equal)))
    (setf (gethash "concurrency" arguments) "many")
    (check-error "integer type"
                 (lambda ()
                   (parallel-lode::parallel--bounded-integer
                    arguments "concurrency" 4 1 8)))))

(defun test-html ()
  (check "html text"
         (parallel-lode::parallel--html-text
          (concatenate 'string
                       "<html><head><title>T &amp; U</title>"
                       "<style>.x{}</style></head><body>"
                       "<p>Hello &amp; good</p>"
                       "<script>bad()</script>"
                       "<p>Second<br>line</p></body></html>"))
         "T & U
Hello & good
Second
line")
  (check "html comment"
         (parallel-lode::parallel--html-text "a<!-- hidden -->b")
         "ab")
  (check "html title"
         (parallel-lode::parallel--html-title
          "<html><title>A &amp; B</title></html>")
         "A & B")
  (check "entities"
         (parallel-lode::parallel--decode-entities "&#65;&#x42;&nbsp;&lt;")
         "AB <")
  (check "unknown entity"
         (parallel-lode::parallel--decode-entities "&bogus;")
         "&bogus;"))

(defun test-report ()
  (check "report"
         (parallel-lode::parallel--render-report
          (list (list :url          "https://a.example"
                      :status       200
                      :content-type "text/html"
                      :title        "A"
                      :length       4
                      :text         "body")
                (list :url   "https://b.example"
                      :error "boom")))
           (format nil
                   (concatenate 'string
                                "1. https://a.example~%"
                                "   status 200, text/html, 4 characters; title: A~%"
                                "~%body~%~%"
                                "2. https://b.example~%"
                                "   error: boom~%~%")))
  (check "truncate"
         (parallel-lode::parallel--truncate "abcdef" 3)
         "abc... [truncated]")
  (check "keep short"
         (parallel-lode::parallel--truncate "abc" 3)
         "abc"))

(defun test-state ()
  (let ((parallel-lode::*active-p* nil))
    (check-error "inactive fetch"
                 (lambda ()
                   (parallel-lode::parallel--fetch-report
                    (url-arguments "https://a.example")))))
  (let ((cleanup (parallel-lode:activate nil)))
    (check-true "active after activate" parallel-lode::*active-p*)
    (funcall cleanup)
    (check "inactive after cleanup" parallel-lode::*active-p* nil)))

(defun test-search-queries ()
  (check "search queries"
         (parallel-lode::parallel--search-queries
          (search-arguments "search_queries" "alpha beta
gamma delta"))
         '("alpha beta" "gamma delta"))
  (check-error "empty search queries"
               (lambda ()
                 (parallel-lode::parallel--search-queries
                  (make-hash-table :test #'equal))))
  (check-error "too many search queries"
               (lambda ()
                 (parallel-lode::parallel--search-queries
                  (search-arguments "search_queries"
                                    (format nil "~{~A~%~}"
                                            '("a" "b" "c" "d" "e" "f"))))))
  (check-error "long search query"
               (lambda ()
                 (parallel-lode::parallel--search-queries
                  (search-arguments "search_queries"
                                    (make-string 201 :initial-element #\a))))))

(defun test-search-mode ()
  (check "default search mode"
         (parallel-lode::parallel--search-mode (make-hash-table :test #'equal))
         "fast")
  (check "upper search mode"
         (parallel-lode::parallel--search-mode
          (search-arguments "mode" " TURBO "))
         "turbo")
  (check-error "unknown search mode"
               (lambda ()
                 (parallel-lode::parallel--search-mode
                  (search-arguments "mode" "quick"))))
  (check "date"
         (parallel-lode::parallel--date-p "2026-01-01")
         t)
  (check "short date"
         (parallel-lode::parallel--date-p "2026-1-1")
         nil)
  (check-error "bad date argument"
               (lambda ()
                 (parallel-lode::parallel--after-date
                  (search-arguments "after_date" "January 2026")))))

(defun test-search-key ()
  (let ((parallel-lode::*api-key-variable* "PARALLEL_LODE_TEST_UNSET_KEY"))
    (check-error "missing api key"
                 (lambda ()
                   (parallel-lode::parallel--api-key))))
  (check "api key text"
         (parallel-lode::parallel--api-key-value " key ")
         "key")
  (check-error "blank api key"
               (lambda ()
                 (parallel-lode::parallel--api-key-value "  "))))

(defun test-search-request ()
  (let* ((arguments (search-arguments
                     "objective"       "Find release notes."
                     "search_queries"  "release notes
version history"
                     "mode"            "turbo"
                     "max_results"     99
                     "max_characters"  500
                     "include_domains" "example.com
*.example.org"
                     "exclude_domains" "example.com/archive/*"
                     "after_date"      "2026-01-01"))
         (request  (parallel-lode::parallel--parse-json
                    (parallel-lode::parallel--search-request arguments)))
         (advanced (parallel-lode::parallel--json-get request "advanced_settings"))
         (policy   (parallel-lode::parallel--json-get advanced "source_policy")))
    (check "request queries"
           (parallel-lode::parallel--json-list
            (parallel-lode::parallel--json-get request "search_queries"))
           '("release notes" "version history"))
    (check "request objective"
           (parallel-lode::parallel--json-get request "objective")
           "Find release notes.")
    (check "request mode"
           (parallel-lode::parallel--json-get request "mode")
           "turbo")
    (check "request characters"
           (parallel-lode::parallel--json-get request "max_chars_total")
           1000)
    (check "request results"
           (parallel-lode::parallel--json-get advanced "max_results")
           20)
    (check "request include"
           (parallel-lode::parallel--json-list
            (parallel-lode::parallel--json-get policy "include_domains"))
           '("example.com" "*.example.org"))
    (check "request exclude"
           (parallel-lode::parallel--json-list
            (parallel-lode::parallel--json-get policy "exclude_domains"))
           '("example.com/archive/*"))
    (check "request after date"
           (parallel-lode::parallel--json-get policy "after_date")
           "2026-01-01"))
  (let* ((arguments (search-arguments "search_queries" "alpha"))
         (request   (parallel-lode::parallel--parse-json
                     (parallel-lode::parallel--search-request arguments))))
    (check "minimal request keys"
           (sort (loop for key being the hash-keys of request collect key)
                 #'string<)
           '("mode" "search_queries"))
    (check "minimal request mode"
           (parallel-lode::parallel--json-get request "mode")
           "fast")))

(defun test-search-report ()
  (let* ((json (concatenate 'string
                            "{\"search_id\":\"search_1\",\"results\":["
                            "{\"url\":\"https://a.example/1\","
                            "\"title\":\"A title\","
                            "\"publish_date\":\"2026-02-03\","
                            "\"excerpts\":[\"First excerpt.\",\"Second excerpt.\"]},"
                            "{\"url\":\"https://b.example/2\",\"title\":null,"
                            "\"excerpts\":[]}],"
                            "\"warnings\":[\"input reduced\"]}"))
         (report (parallel-lode::parallel--render-search-report
                  (parallel-lode::parallel--parse-json json))))
    (check "search report" report
           (format nil
                   (concatenate 'string
                                "search search_1, 2 results~%"
                                "warning: input reduced~%"
                                "~%1. A title~%"
                                "   https://a.example/1~%"
                                "   published 2026-02-03~%"
                                "~%First excerpt.~%"
                                "~%Second excerpt.~%"
                                "~%2. https://b.example/2~%")))
    (check "empty search report"
           (parallel-lode::parallel--render-search-report
            (parallel-lode::parallel--parse-json "{\"results\":[]}"))
           (format nil "search unknown, 0 results~%"))))

;;;; -- Entry --

(defun run-tests ()
  "Run every test case and signal an error when one check fails."
  (let ((*checks*   0)
        (*failures* 0))
    (test-lines)
    (test-urls)
    (test-integer)
    (test-html)
      (test-report)
      (test-search-queries)
      (test-search-mode)
      (test-search-key)
      (test-search-request)
      (test-search-report)
    (test-state)
    (format t "~&~D checks, ~D failed.~%" *checks* *failures*)
    (when (plusp *failures*)
      (error "~D checks failed." *failures*))
    t))
