#!/usr/bin/env ec
;; Summarise a web server access log: requests, errors and bytes per route.
;;
;; Usage: ./access-log.ec [FILE]
;; With no FILE, a small built-in log is summarised instead.

(ns access-log
  (:require [clojure.string :as str]))

(def line-pattern
  (re-pattern "^(\\S+) \"(GET|POST|PUT|DELETE) (\\S+)\" (\\d{3}) (\\d+)$"))

(def sample-log
  (str/join "\n"
    ["10.0.0.4 \"GET /orders/17\" 200 512"
     "10.0.0.9 \"GET /orders/18?full=1\" 200 2048"
     "10.0.0.4 \"POST /orders\" 201 64"
     "10.0.0.7 \"GET /orders/oops\" 500 31"
     "not a log line"
     "10.0.0.9 \"GET /health\" 200 2"]))

(defn route
  "Drop the query string and replace numeric path segments with `:id`."
  [path]
  (-> path
      (str/split #"\?")
      first
      (str/replace #"/\d+" "/:id")))

(defn parse-line
  "Parse one log line into a map, or return nil when it is malformed."
  [line]
  (when-let [[_ client verb path status size] (re-find line-pattern line)]
    {:client client
     :route  (str verb " " (route path))
     :status (parse-long status)
     :bytes  (parse-long size)}))

(defn add-entry
  "Fold one parsed entry into the running per-route summary."
  [summary {:keys [route status bytes]}]
  (update summary route
          (fn [row]
            (let [{:keys [hits errors total]} (or row {:hits 0 :errors 0 :total 0})]
              {:hits   (inc hits)
               :errors (if (>= status 500) (inc errors) errors)
               :total  (+ total bytes)}))))

(defn summarise [text]
  (->> (str/split-lines text)
       (keep parse-line)
       (reduce add-entry {})))

(defn print-report [summary]
  (doseq [[route {:keys [hits errors total]}] (sort-by key summary)]
    (println (str route "  hits=" hits " errors=" errors " bytes=" total))))

(let [file (first (ec.sys/argv))]
  (print-report (summarise (if file (slurp file) sample-log))))
