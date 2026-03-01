(ns markup.core-test
  (:require
   [clojure.test :refer [deftest testing is]]
   [clojure.string :as str]
   [markup.core :as core]))

(defn paragraph [body & {:keys [open?] :or {open? true}}]
  {:type :paragraph :body body :open? open?})

(defn list-item [content-column children & {:keys [open?] :or {open? true}}]
  {:type :list-item :open? open? :content-column content-column :children children})

(defn unordered-list [bullet-type children & {:keys [open?] :or {open? true}}]
  {:type :unordered-list :open? open? :bullet-type bullet-type :children children})

(deftest block-parser-test
  (testing "An empty string adds nothing to the document"
    (is (= core/new-doc
           (core/parse-line core/new-doc ""))))

  (testing "Unadorned text adds a paragraph child"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "text"
                        :open? true}]}
           (core/parse-line core/new-doc "text"))))

  (testing "A second line of unadorned text adds to open paragraph"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "line 1\nline 2"
                        :open? true}]}
           (-> core/new-doc
               (core/parse-line "line 1")
               (core/parse-line "line 2")))))

  (testing "An empty line closes the paragraph"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "line 1\nline 2"
                        :open? false}]}
           (-> core/new-doc
               (core/parse-line "line 1")
               (core/parse-line "line 2")
               (core/parse-line "")))))

  (testing "Text separated by an empty line is a new paragraph"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "paragraph 1"
                        :open? false}

                       {:type :paragraph
                        :body "paragraph 2"
                        :open? true}]}
           (-> core/new-doc
               (core/parse-line "paragraph 1")
               (core/parse-line "")
               (core/parse-line "paragraph 2")))))

  (testing "Headings with levels 1-6 with space separator is allowed"
    (doseq [n (range 1 (inc 6))
            :let [hashes (apply str (repeat n "#"))
                  body (str "heading " n)
                  heading-str (str hashes " " body)]]
      (testing (str "Level " n)
        (is (= {:type :document
                :children [{:type :heading
                            :level n
                            :open? false
                            :body body}]}
               (core/parse-line core/new-doc heading-str))))))

  (testing "Headings with levels 1-6 with tab separator is allowed"
    (doseq [n (range 1 (inc 6))
            :let [hashes (apply str (repeat n "#"))
                  body (str "heading " n)
                  heading-str (str hashes \tab body)]]
      (testing (str "Level " n)
        (is (= {:type :document
                :children [{:type :heading
                            :level n
                            :open? false
                            :body body}]}
               (core/parse-line core/new-doc heading-str))))))

  (testing "A heading breaks up a paragraph"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "paragraph 1"
                        :open? false}

                       {:type :heading
                        :level 1
                        :open? false
                        :body "heading 1"}

                       {:type :paragraph
                        :body "paragraph 2"
                        :open? true}]}
           (-> core/new-doc
               (core/parse-line "paragraph 1")
               (core/parse-line "# heading 1")
               (core/parse-line "paragraph 2")))))

  (testing "Heading level 7 is not allowed"
    (is (= :paragraph
           (-> (core/parse-line core/new-doc "####### heading 7")
               :children first :type))))

  (testing "Headings require space or tab after hashes"
    (is (= :paragraph
           (-> (core/parse-line core/new-doc "######heading 6")
               :children first :type))))

  (testing "Leading spaces or tabs are ignored in heading content"
    (let [heading-str "###   \t\t heading 3"]
      (is (= {:type :document
              :children [{:type :heading
                          :level 3
                          :open? false
                          :body "heading 3"}]}
             (core/parse-line core/new-doc heading-str)))))

  (testing "Trailing spaces or tabs are ignored in heading content"
    (let [heading-str "### heading 3   \t\t  "]
      (is (= {:type :document
              :children [{:type :heading
                          :level 3
                          :open? false
                          :body "heading 3"}]}
             (core/parse-line core/new-doc heading-str)))))

  (testing "Headings can be empty"
    (let [heading-str "###"]
      (is (= {:type :document
              :children [{:type :heading
                          :level 3
                          :open? false
                          :body ""}]}
             (core/parse-line core/new-doc heading-str)))))

  (testing "Headings with only whitespace content are empty"
    (let [heading-str "###  \t\t   "]
      (is (= {:type :document
              :children [{:type :heading
                          :level 3
                          :open? false
                          :body ""}]}
             (core/parse-line core/new-doc heading-str)))))

  (testing "An unordered list can begin with a `-`"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \-
                        :children [{:type :list-item
                                    :open? true
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "- list item"))))

  (testing "An unodered list can have more than one element"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \-
                        :children [{:type :list-item
                                    :open? false
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item 1"
                                                :open? false}]}

                                   {:type :list-item
                                    :open? true
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "- list item 1")
               (core/parse-line "- list item 2")))))

  (testing "A list element can span more than one line"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \-
                        :children [{:type :list-item
                                    :open? false
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item 1\ncontinues"
                                                :open? false}]}

                                   {:type :list-item
                                    :open? true
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "- list item 1")
               (core/parse-line "  continues")
               (core/parse-line "- list item 2")))))

  (testing "An unordered list can begin with a `+`"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \+
                        :children [{:type :list-item
                                    :open? true
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "+ list item"))))

  (testing "An unordered list can begin with a `*`"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \*
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "* list item"))))

  (testing "There must be at least one whitespace char after bullet list marker"
    (is (= :paragraph
           (-> (core/parse-line core/new-doc "+not a list item")
               :children first :type))))

  (testing "A tab can be the separator between bullet list marker and text"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \*
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "*\tlist item"))))

  (testing "A list item with a different bullet type starts a new list"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? false
                        :bullet-type \*
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list 1"
                                                :open? false}]}]}

                       {:type :unordered-list
                        :open? true
                        :bullet-type \-
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "* list 1")
               (core/parse-line "- list 2")))))

  (testing "A list may contain blocks separated by a blank line"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? true
                        :bullet-type \*
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list 1"
                                                :open? false}
                                               {:type :paragraph
                                                :body "continues"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "* list 1")
               (core/parse-line "")
               (core/parse-line "  continues")))))

  (testing "Insufficient indetation after blank line interrupts list item"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? false
                        :bullet-type \*
                        :children [{:type :list-item
                                    :open? false
                                    :content-column 2
                                    :children [{:type :paragraph
                                                :body "list 1"
                                                :open? false}]}]}
                       {:type :paragraph
                        :body "does not continue"
                        :open? true}]}
           (-> core/new-doc
               (core/parse-line "* list 1")
               (core/parse-line "")
               (core/parse-line " does not continue")))))

  (testing "An ordered list can begin with a `1.`"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 1
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "1. list item"))))

  (testing "An ordered list can have more than one list element"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 1
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list item 1"
                                                :open? false}]}
                                   {:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "1. list item 1")
               (core/parse-line "1. list item 2")))))

  (testing "Encountering an ordered list item ends an unordered list"
    (is (= {:type :document
            :children [{:type :unordered-list
                        :open? false
                        :bullet-type \*
                        :children [{:type :list-item
                                    :content-column 2
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list 1"
                                                :open? false}]}]}

                       {:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 1
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "* list 1")
               (core/parse-line "1. list 2")))))

  (testing "An the first number in an ordered list determines the list start"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 2
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list item 1"
                                                :open? false}]}
                                   {:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "2. list item 1")
               (core/parse-line "1. list item 2")))))

  (testing "Ordered list items can span multiple lines"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 2
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list item 1\ncontinues"
                                                :open? false}]}
                                   {:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "2. list item 1")
               (core/parse-line "   continues")
               (core/parse-line "1. list item 2")))))

  (testing "Ordered list items can contain empty lines"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \.
                        :start 2
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? false
                                    :children [{:type :paragraph
                                                :body "list item 1"
                                                :open? false}
                                               {:type :paragraph
                                                :body "continues"
                                                :open? false}]}
                                   {:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item 2"
                                                :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "2. list item 1")
               (core/parse-line "")
               (core/parse-line "   continues")
               (core/parse-line "1. list item 2")))))

  (testing "Insufficient indentation after blank line interrupts ordered list item"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? false
                        :delimiter \.
                        :start 1
                        :children [{:type :list-item
                                    :open? false
                                    :content-column 3
                                    :children [{:type :paragraph
                                                :body "list 1"
                                                :open? false}]}]}
                       {:type :paragraph
                        :body "does not continue"
                        :open? true}]}
           (-> core/new-doc
               (core/parse-line "1. list 1")
               (core/parse-line "")
               (core/parse-line " does not continue")))))

  (testing "An ordered list cannot begin with a negative number"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "-1. list item"
                        :open? true}]}
           (core/parse-line core/new-doc "-1. list item"))))

  (testing "An ordered list can use `)` as a separator char"
    (is (= {:type :document
            :children [{:type :ordered-list
                        :open? true
                        :delimiter \)
                        :start 1
                        :children [{:type :list-item
                                    :content-column 3
                                    :open? true
                                    :children [{:type :paragraph
                                                :body "list item"
                                                :open? true}]}]}]}
           (core/parse-line core/new-doc "1) list item"))))

  (testing "A different delimiter starts a new list"
    (is (=  {:type :document
             :children [{:type :ordered-list
                         :open? false
                         :delimiter \.
                         :start 1
                         :children [{:type :list-item
                                     :content-column 3
                                     :open? false
                                     :children [{:type :paragraph
                                                 :body "list item 1"
                                                 :open? false}]}]}
                        {:type :ordered-list
                         :open? true
                         :delimiter \)
                         :start 1
                         :children [{:type :list-item
                                     :content-column 3
                                     :open? true
                                     :children [{:type :paragraph
                                                 :body "list item 1"
                                                 :open? true}]}]}]}
            (-> core/new-doc
                (core/parse-line "1. list item 1")
                (core/parse-line "1) list item 1")))))

  (testing "Thematic break can be formed from"
    (testing "three `-`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "---"))))

    (testing "three `*`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "***"))))

    (testing "three `_`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "___")))))

  (testing "More than 3 characters can be used"
    (testing "many `-`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "---------------------"))))

    (testing "many `*`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "*********************"))))

    (testing "many `_`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "_____________________")))))

  (testing "A thematic break can have spaces between the chars"
    (testing "with `-`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "- - -"))))

    (testing "with `*`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "* * *"))))

    (testing "with `_`"
      (is (= {:type :document
              :children [{:type :thematic-break}]}
             (core/parse-line core/new-doc "_ _ _")))))

  (testing "No other characters can occur in thematic break string"
    (testing "at the beginning"
      (is (not= :thematic-break
                (-> (core/parse-line core/new-doc "*--------")
                    :children
                    first
                    :type))))

    (testing "at the end"
      (is (not= :thematic-break
                (-> (core/parse-line core/new-doc "--------*")
                    :children
                    first
                    :type))))

    (testing "in the middle"
      (is (not= :thematic-break
                (-> (core/parse-line core/new-doc "----*----")
                    :children
                    first
                    :type)))))

  (testing "Encountering a thematic break `---` closes all open blocks"
    (is (= {:type :document
            :children [{:type :paragraph
                        :body "text"
                        :open? false}
                       {:type :thematic-break}]}
           (-> core/new-doc
               (core/parse-line "text")
               (core/parse-line "---")))))

  (testing "A nested unordered list appears as a child of the parent list item"
    (is (= {:type :document
            :children
            [{:type :unordered-list
              :open? true
              :bullet-type \-
              :children
              [{:type :list-item
                :open? true
                :content-column 2
                :children
                [{:type :paragraph
                  :body "top level"
                  :open? false}
                 {:type :unordered-list
                  :open? true
                  :bullet-type \-
                  :children
                  [{:type :list-item
                    :open? true
                    :content-column 4
                    :children
                    [{:type :paragraph
                      :body "nested"
                      :open? true}]}]}]}]}]}
           (-> core/new-doc
               (core/parse-line "- top level")
               (core/parse-line "  - nested")))))

  (testing "A nested unordered list can have a different bullet type than its parent"
    (is (= {:type :document
            :children
            [{:type :unordered-list
              :open? true
              :bullet-type \-
              :children
              [{:type :list-item
                :open? true
                :content-column 2
                :children
                [{:type :paragraph
                  :body "top level"
                  :open? false}
                 {:type :unordered-list
                  :open? true
                  :bullet-type \*
                  :children
                  [{:type :list-item
                    :open? true
                    :content-column 4
                    :children
                    [{:type :paragraph
                      :body "nested"
                      :open? true}]}]}]}]}]}
           (-> core/new-doc
               (core/parse-line "- top level")
               (core/parse-line "  * nested")))))

  (testing "A nested ordered list can appear inside an unordered list"
    (is (= {:type :document
            :children
            [{:type :unordered-list
              :open? true
              :bullet-type \-
              :children
              [{:type :list-item
                :open? true
                :content-column 2
                :children
                [{:type :paragraph
                  :body "top level"
                  :open? false}
                 {:type :ordered-list
                  :open? true
                  :delimiter \)
                  :start 1
                  :children
                  [{:type :list-item
                    :open? true
                    :content-column 5
                    :children
                    [{:type :paragraph
                      :body "ordered nested"
                      :open? true}]}]}]}]}]}
           (-> core/new-doc
               (core/parse-line "- top level")
               (core/parse-line "  1) ordered nested")))))

  (testing "A sublist does not end the top level list"
    (is (= {:type :document
            :children
            [{:type :unordered-list
              :open? true
              :bullet-type \-
              :children
              [{:type :list-item
                :open? false
                :content-column 2
                :children
                [{:type :paragraph
                  :body "top line 1"
                  :open? false}
                 {:type :ordered-list
                  :open? false
                  :delimiter \.
                  :start 1
                  :children
                  [{:type :list-item
                    :open? false
                    :content-column 5
                    :children
                    [{:type :paragraph
                      :body "nested 1"
                      :open? false}]}]}]}
               {:type :list-item
                :open? true
                :content-column 2
                :children [{:type :paragraph
                            :body "top line 2"
                            :open? true}]}]}]}
           (-> core/new-doc
               (core/parse-line "- top line 1")
               (core/parse-line "  1. nested 1")
               (core/parse-line "- top line 2")))))

  (testing "Sublists can be arbitrarily deeply nested"
    (is (= {:type :document,
            :children
            [{:type :unordered-list,
              :open? true,
              :bullet-type \-,
              :children
              [{:type :list-item,
                :open? false,
                :content-column 2,
                :children
                [{:type :paragraph, :open? false, :body "level 0"}
                 {:type :unordered-list,
                  :open? false,
                  :bullet-type \*,
                  :children
                  [{:type :list-item,
                    :open? false,
                    :content-column 4,
                    :children
                    [{:type :paragraph, :open? false, :body "sub level 1"}
                     {:type :ordered-list,
                      :open? false,
                      :delimiter \.,
                      :start 1,
                      :children
                      [{:type :list-item,
                        :open? false,
                        :content-column 7,
                        :children
                        [{:type :paragraph,
                          :open? false,
                          :body "sub level 2"}]}]}]}]}]}
               {:type :list-item,
                :open? true,
                :content-column 2,
                :children
                [{:type :paragraph, :open? true, :body "back to level 0"}]}]}]}
           (-> core/new-doc
               (core/parse-line "- level 0")
               (core/parse-line "  * sub level 1")
               (core/parse-line "    1. sub level 2")
               (core/parse-line "- back to level 0"))))))
