(ns markup.core
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.zip :as zip]
   [ring.adapter.jetty :refer [run-jetty]]))

(def container-types #{:document :list-item :unordered-list :ordered-list})

(defn container?
  [node]
  (contains? container-types (:type node)))

 (def new-doc
  {:type :document
   :children []})

(defn paragraph
  [text]
  {:type :paragraph
   :open? true
   :body (str/trim text)})

(defn doc-zip
  [root]
  (zip/zipper
   container?
   (fn [node] (seq (:children node)))
   (fn [node children] (assoc node :children (vec children)))
   root))

(defn heading-level
  [text]
  (->> text
       (take-while #(= \# %))
       count))

(defn heading?
  [text]
  (let [level (heading-level text)]
    (and (< 0 level 7)
         (or (= (count text) level) ; heading content is empty
             (contains? #{\space \tab} (nth text level))))))

(defn strip-hashes
  [text]
  (subs text (heading-level text)))

(defn heading
  [text]
  {:type :heading
   :open? false
   :level (heading-level text)
   :body (-> text strip-hashes str/trim)})

(defn last-child-open?
  [node]
  (:open? (last (:children node))))

(defn close-last-child
  [node]
  (-> (doc-zip node)
      zip/down
      zip/rightmost
      (zip/edit assoc :open? false)
      zip/root))

(defn parse-heading
  [doc text]
  (cond-> doc
    (last-child-open? doc)
    close-last-child

    :always
    (update :children conj (heading text))))


(def unordered-list-pattern #"(\s*)([-+*])(\s+)(.*)")

(defn unordered-list-item?
  [text]
  (some? (re-matches unordered-list-pattern text)))

(def ordered-list-pattern #"(\s*)(\d+)([\.\)])(\s*)(.*)")

(defn ordered-list-item?
  [text]
  (some? (re-matches ordered-list-pattern text)))

(defn list-item?
  [text]
  (or (unordered-list-item? text)
      (ordered-list-item? text)))

(defn delimeter
  [text]
  (when-let [[_ _ _ sep] (re-matches ordered-list-pattern text)]
    (first sep)))

(defn bullet-type
  [text]
  (when-let [[_ _ bullet] (re-matches unordered-list-pattern text)]
    (first bullet)))

(defn content-column
  [text]
  (if (unordered-list-item? text)
    (let [[_ leading bullet spaces] (re-matches unordered-list-pattern text)]
      (+ (count leading) (count bullet) (count spaces)))
    (let [[_ leading digits sep spaces] (re-matches ordered-list-pattern text)]
      (+ (count leading) (count digits) (count sep) (count spaces)))))

(defn leading-whitespace
  [text]
  (count (take-while #(Character/isWhitespace %) text)))

(defn list-item
  ([text]
   (let [content-start (content-column text)]
     {:type :list-item
      :open? true
      :content-column content-start
      :children [(paragraph (subs text content-start))]})))

(defn unordered-list
  [text]
  {:type :unordered-list
   :open? true
   :bullet-type (bullet-type text)
   :children [(list-item text)]})

(defn ordered-list
  [text]
  (let [[_ _ num sep]
        (re-matches ordered-list-pattern text)]
    {:type :ordered-list
     :open? true
     :delimiter (delimeter text)
     :start (parse-long num)
     :children [(list-item text)]}))

;; TODO: Update this so that it  never returns nil,
;;       If no child nodes are open then return root document
(defn find-deepest-open-loc
  "Returns zipper location of the deepest open block, or nil if none exists."
  [doc]
  (loop [loc (-> (doc-zip doc) zip/down zip/rightmost)]
    (when (and loc (:open? (zip/node loc)))
      (let [node (zip/node loc)]
        (when (:open? node)
          (if (last-child-open? node)
            (recur (-> loc zip/down zip/rightmost))
            loc))))))

(defn append-paragraph
  [doc text]
  (-> (find-deepest-open-loc doc)
      (zip/edit update :body #(str % \newline (str/trim text)))
      (zip/root)))

(defn close-deepest-open-block
  [doc]
  (-> (find-deepest-open-loc doc)
      (zip/edit assoc :open? false)
      (zip/root)))

(defn get-deepest-open-block
  [doc]
  (some-> (find-deepest-open-loc doc)
          zip/node))

(defn add-child
  [doc node]
  (if-let [loc (find-deepest-open-loc doc)]
    (-> loc
        (zip/edit update :children conj node)
        (zip/root))
    (update doc :children conj node)))

(defn new-list [line]
  (if (unordered-list-item? line)
    (unordered-list line)
    (ordered-list line)))

(defn parse-list-item
  [doc line]
  (let [open-block           (get-deepest-open-block doc)
        open-block-type      (:type open-block)
        open-block-is-list?  (#{:unordered-list :ordered-list} open-block-type)
        line-item-type       (if (unordered-list-item? line) :unordered-list :ordered-list)
        starts-sublist?      (and (= open-block-type :list-item)
                                  (= (:content-column open-block) (leading-whitespace line)))
        different-bullet?    (and (= open-block-type line-item-type :unordered-list)
                                  (not= (bullet-type line) (:bullet-type open-block)))
        different-delimiter? (and (= open-block-type line-item-type :ordered-list)
                                  (not= (delimeter line) (:delimiter open-block)))
        different-list-type? (and open-block-is-list?
                                  (not= line-item-type open-block-type))
        needs-close?         (or (= open-block-type :list-item)
                                 (= open-block-type :paragraph)
                                 different-bullet?
                                 different-list-type?
                                 different-delimiter?)]
    (cond
      starts-sublist?     (add-child doc (new-list line))
      needs-close?        (-> doc close-deepest-open-block (recur line))
      open-block-is-list? (add-child doc (list-item line))
      :else               (add-child doc (new-list line)))))

(defn handle-blank-line
  [doc]
  (if (some? (get-deepest-open-block doc))
    (close-deepest-open-block doc)
    doc))

(defn parse-paragraph
  [doc line]
  (let [open-block (get-deepest-open-block doc)
        open-list-item? (= :list-item (:type open-block))
        line-indented-as-list? (= (:content-column open-block)
                                  (leading-whitespace line))]
    (cond
      ;; If the deepest open block is a list-item, and the current line
      ;; is indented at the same level as the list, add this line
      ;; as a new paragraph in the list-item
      (and open-list-item? line-indented-as-list?)
      (add-child doc (paragraph line))

      ;; If the deepest open block is a list, but the line is
      ;; insufficiently, this line closes the list. We close the list item,
      ;; close the list, and we recurse
      (and open-list-item? (not line-indented-as-list?))
      (-> doc
          close-deepest-open-block ;; close list-item
          close-deepest-open-block ;; close list
          (recur line))

      ;; If the block is open, but it isn't a list-item, it must
      ;; be a paragraph. We just append the new text to the paragraph
      (some? open-block)
      (append-paragraph doc line)

      ;; There are no open child blocks. We start a new paragraph at the root
      :else
      (add-child doc (paragraph line)))))

(defn close-all-open-blocks
  [doc]
  (loop [doc doc]
    (if (:open? (get-deepest-open-block doc))
      (recur (close-deepest-open-block doc))
      doc)))

(defn thematic-break?
  [line]
  (let [line (str/replace line " " "")]
    (and (every? #(= % (first line)) (rest line))
         (or (str/starts-with? line "---")
             (str/starts-with? line "***")
             (str/starts-with? line "___")))))

(defn handle-thematic-break
  [doc]
  (-> doc
      close-all-open-blocks
      (add-child {:type :thematic-break})))

(defn parse-line
  [doc line]
  (cond
    (str/blank? line)      (handle-blank-line doc)
    (thematic-break? line) (handle-thematic-break doc)
    (list-item? line)      (parse-list-item doc line)
    (heading? line)        (parse-heading doc line)
    :else                  (parse-paragraph doc line)))

(defn wrap-html
  [content]
  (str "<!DOCTYPE html>
        <html>
          <head><title>My Slides</title></head>
          <body>" content "</body>
        </html>"))

(def error-404
  {:status 404
   :body (wrap-html "<h1>404 not found</h1>")})

(defn handler
  [request]
  (let [uri (:uri request)
        resource (if (= uri "/") "/presentation.md" uri)
        file (io/file (str "resources/public" resource))]
    (if (.exists file)
      {:status 200
       :headers {"Content-type" "text/plain"}
       :body file}
      error-404)))

(defonce server (atom nil))

(defn start []
  (reset! server (run-jetty #'handler {:port 3000 :join? false})))

(defn stop []
  (when @server
    (.stop @server)
    (reset! server nil)))

(defn restart []
  (stop)
  (start))

(comment
  (start)
  (stop)
  (restart)
  )
