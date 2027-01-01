;;; test-fate-currency.el --- Tests for fate-currency -*- lexical-binding: t; -*-

;; Run with `make test'.  Skipped when plz is not installed.

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../user-lisp" (file-name-directory
                                                         (or load-file-name buffer-file-name))))
(defvar fate-cache-directory temporary-file-directory)
(defconst fcur-test--usable (require 'plz nil t))
(when fcur-test--usable
  (let ((load-prefer-newer t)) (require 'fate-currency)))

(defun fcur-test--points (source reply)
  "Return the points of REPLY from SOURCE, of a rate in CNY."
  (with-temp-buffer
    (insert reply)
    (goto-char (point-min))
    (funcall (fate/currency--adapter-get source :parse) "XXX" "CNY")))

(defun fcur-test--time (s) "Return the time S names." (float-time (date-to-time s)))

(ert-deftest fate-currency-yahoo ()
  (skip-unless fcur-test--usable)
  (should (equal (fcur-test--points
                  'yahoo "{\"chart\":{\"result\":[{\"timestamp\":[10,20,30],\
\"indicators\":{\"quote\":[{\"close\":[1.5,null,2.5]}]}}]}}")
                 '((10 . 1.5) (30 . 2.5)))))

(ert-deftest fate-currency-sina ()
  (skip-unless fcur-test--usable)
  (let ((minutes "v=([{\"d\":\"2027-01-01 02:40:00\",\"o\":\"7\",\"h\":\"7\",\"l\":\"7\",\"c\":\"5.0\"},\
{\"d\":\"2027-01-01 02:45:00\",\"o\":\"7\",\"l\":\"7\",\"h\":\"7\",\"c\":4.0}]);"))
    ;; Times are China's.
    (should (equal (fcur-test--points 'sina minutes)
                   (list (cons (fcur-test--time "2026-12-31 18:40:00 +0000") 5.0)
                         (cons (fcur-test--time "2026-12-31 18:45:00 +0000") 4.0)))))
  (should (equal (fcur-test--points 'sina "v=(\"2026-12-30,1,2,3,4.5,|2026-12-31,6.6,6.5,6.7,6.25\");")
                 (list (cons (fcur-test--time "2026-12-30 00:00:00") 4.5)
                       (cons (fcur-test--time "2026-12-31 00:00:00") 6.25))))
  (should-not (fcur-test--points 'sina "v=(null);")))

(ert-deftest fate-currency-wise ()
  (skip-unless fcur-test--usable)
  (should (equal (fcur-test--points
                  'wise "[{\"source\":\"XXX\",\"target\":\"CNY\",\"value\":6.5,\"time\":10000},\
{\"source\":\"XXX\",\"target\":\"CNY\",\"value\":6.25,\"time\":20500}]")
                 '((10.0 . 6.5) (20.5 . 6.25)))))

(ert-deftest fate-currency-frankfurter ()
  (skip-unless fcur-test--usable)
  (should (equal (fcur-test--points
                  'frankfurter "{\"rates\":{\"2026-12-30\":{\"CNY\":6.5},\"2026-12-31\":{\"CNY\":6.25}}}")
                 (list (cons (fcur-test--time "2026-12-30 00:00:00") 6.5)
                       (cons (fcur-test--time "2026-12-31 00:00:00") 6.25)))))

(ert-deftest fate-currency-data-range ()
  (skip-unless fcur-test--usable)
  (let* ((now (float-time)) (day 86400)
         (points (list (cons (- now (* 3 day)) 1) (cons (- now 60) 2) (cons now 3))))
    (should (equal (fate/currency--data 'sina points 1)
                   (list :source 'sina :price 3 :points (vconcat (cdr points)))))
    (should-not (fate/currency--data 'sina nil 1))
    (should-not (fate/currency--data 'sina (list (cons (- now (* 11 day)) 1)) 1))))

(ert-deftest fate-currency-falls-back-in-order ()
  (skip-unless fcur-test--usable)
  (let ((fate-currency-sources '(frankfurter sina yahoo))
        (fate-currency--cache (make-hash-table :test #'equal))
        asked)
    (cl-letf (((symbol-function 'plz)
               (lambda (_ url &rest args)
                 (push url asked)
                 (if (string-search "yahoo" url)
                     (funcall (plist-get args :then) '(:source yahoo :price 2))
                   (if (string-search "sina" url)
                       (funcall (plist-get args :then) nil)
                     (funcall (plist-get args :else) nil))))))
      (fate/currency--get "USD" "CNY" "1d")
      (should (equal (fate/currency--get "USD" "CNY" "1d") '(:source yahoo :price 2)))
      (should (equal (mapcar (lambda (u) (and (string-match "frankfurter\\|MinK\\|DayK\\|yahoo" u)
                                              (match-string 0 u)))
                             (reverse asked))
                     '("frankfurter" "MinK" "DayK" "yahoo"))))))

(ert-deftest fate-currency-in-usd-is-turned-around ()
  (skip-unless fcur-test--usable)
  (let ((fate-currency-sources '(frankfurter))
        (fate-currency--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'plz)
               (lambda (_ url &rest args)
                 (should (string-search "base=USD&symbols=CNY" url))
                 (with-temp-buffer
                   (insert (format-time-string "{\"rates\":{\"%F\":{\"CNY\":8.0}}}"))
                   (goto-char (point-min))
                   (funcall (plist-get args :then) (funcall (plist-get args :as)))))))
      (fate/currency--get "CNY" "USD" "1d")
      (should (= 0.125 (plist-get (fate/currency--get "CNY" "USD" "1d") :price))))))

(provide 'test-fate-currency)
;;; test-fate-currency.el ends here
