(ns relatum.csv-test
  (:require [clojure.test :refer [deftest is testing]]
            [relatum.core :as rc]
            [relatum.csv :as csv]
            [relatum.schema :as s]
            [relatum.type :as type]))

(defn- err [thunk]
  (try (thunk) nil
       (catch Throwable e
         (loop [e e]
           (cond (nil? e) nil
                 (:relatum/error (ex-data e)) (ex-data e)
                 :else (recur (ex-cause e)))))))

;; ---- reading a value from text ----------------------------------------------

(deftest read-value-per-kind
  (doseq [[t s v] [[:int "42" 42] [:int " -7 " -7]
                   [:real "1.5" 1.5] [:real "2" 2.0]
                   [:bool "true" true] [:bool "FALSE" false] [:bool "1" true] [:bool "0" false]
                   [:text " keep spaces " " keep spaces "] ["varchar(3)" "abcd" "abcd"]
                   [:keyword "active" :active] [:keyword ":active" :active] [:keyword "a/b" :a/b]
                   [:uuid "123e4567-e89b-12d3-a456-426614174000"
                    #uuid "123e4567-e89b-12d3-a456-426614174000"]
                   [:date "2024-01-02" (java.time.LocalDate/parse "2024-01-02")]
                   [:timestamp "2024-01-02T03:04:05Z" (java.time.Instant/parse "2024-01-02T03:04:05Z")]]]
    (is (= {:ok true :value v} (type/read-value (type/parse-type t) s)) (str t " " s))))

(deftest read-value-blank-and-nil
  (is (= {:ok true :value nil} (type/read-value (type/parse-type :int) "")))
  (is (= {:ok true :value nil} (type/read-value (type/parse-type :int) "  ")))
  (is (= {:ok true :value nil} (type/read-value (type/parse-type :text) nil)))
  (testing "an empty string is still text"
    (is (= {:ok true :value ""} (type/read-value (type/parse-type :text) "")))))

(deftest read-value-rejects-without-throwing
  (doseq [[t s] [[:int "4.2"] [:int "x"] [:real "abc"] [:bool "maybe"]
                 [:uuid "nope"] [:date "2024-13-45"] [:timestamp "yesterday"]]]
    (let [v (type/read-value (type/parse-type t) s)]
      (is (false? (:ok v)) (str t " " s))
      (is (= :unreadable (:error v))))))

(deftest read-value-passes-typed-values-through
  (is (= {:ok true :value 3} (type/read-value (type/parse-type :int) 3))))

;; ---- reading a row ---------------------------------------------------------

(s/create-table :csv-person
  [[:id      :int  :primary :key]
   [:name    :text]
   [:balance :real :default 0.0]
   [:active  :bool :nullable]
   [:doubled :real :as [* :balance 2]]])

(deftest read-row-types-each-column
  (is (= {:id 1 :name "Ada" :balance 10.5 :active true}
         (s/read-row :csv-person {"id" "1" "name" "Ada" "balance" "10.5" "active" "true"})))
  (testing "keyword keys work too"
    (is (= {:id 1} (s/read-row :csv-person {:id "1"}))))
  (testing "blank leaves the column out, so its default applies"
    (is (= {:id 1 :name "A"} (s/read-row :csv-person {"id" "1" "name" "A" "balance" ""}))))
  (testing "computed columns are ignored, they are derived on insert"
    (is (= {:id 1} (s/read-row :csv-person {"id" "1" "doubled" "99"})))))

(deftest read-row-rejections-name-the-column
  (let [d (err #(s/read-row :csv-person {"id" "one"}))]
    (is (= :unreadable (:relatum/error d)))
    (is (= :id (:column d)))
    (is (= "one" (:value d))))
  (is (= :unknown-column (:relatum/error (err #(s/read-row :csv-person {"nope" "1"}))))))

;; ---- the csv format -------------------------------------------------------

(deftest parse-handles-quotes-and-newlines
  (is (= [["a" "b" "c"] ["1" "2" "3"]] (csv/parse "a,b,c\n1,2,3")))
  (is (= [["a" "b"] ["1" "2"]] (csv/parse "a,b\r\n1,2\r\n")))
  (is (= [["x,y" "say \"hi\"" "two\nlines"]]
         (csv/parse "\"x,y\",\"say \"\"hi\"\"\",\"two\nlines\"")))
  (testing "an unquoted empty field is nil, a quoted one is the empty string"
    (is (= [["a" nil ""]] (csv/parse "a,,\"\""))))
  (testing "a trailing empty field counts"
    (is (= [["a" nil]] (csv/parse "a,"))))
  (is (= [] (csv/parse "")))
  (testing "another separator"
    (is (= [["a" "b"]] (csv/parse "a;b" {:separator \;})))))

(deftest parse-rejects-an-unterminated-quote
  (let [d (err #(csv/parse "a,\"open"))]
    (is (= :csv-unterminated-quote (:relatum/error d)))
    (is (= 1 (:line d)))))

(deftest write-quotes-only-when-needed
  (is (= "a,b\n1,\n" (csv/write [["a" "b"] [1 nil]])))
  (is (= "\"x,y\",\"say \"\"hi\"\"\",\"two\nlines\"\n"
         (csv/write [["x,y" "say \"hi\"" "two\nlines"]])))
  (is (= "a,\"\"\n" (csv/write [["a" ""]])))
  (testing "values print in the form read-value takes back"
    (is (= "active,1.5,true,2024-01-02\n"
           (csv/write [[:active 1.5 true (java.time.LocalDate/parse "2024-01-02")]])))
    (is (= "a/b\n" (csv/write [[:a/b]])))))

(deftest parse-undoes-write
  (let [rows [["a" "b,c" "d\"e" "f\ng" "" nil]]]
    (is (= rows (csv/parse (csv/write rows))))))

;; ---- tables ----------------------------------------------------------------

(deftest insert-loads-a-table
  (let [db (csv/insert (rc/create-db) :csv-person
                       "id,name,balance,active\n1,Ada,100,true\n2,Grace,,\n")]
    (is (= {:id 1 :name "Ada" :balance 100.0 :active true :doubled 200.0}
           (rc/row db :csv-person 1)))
    (is (= {:id 2 :name "Grace" :balance 0.0 :active nil :doubled 0.0}
           (rc/row db :csv-person 2)))))

(deftest insert-without-a-header
  (let [db (csv/insert (rc/create-db) :csv-person "1,Ada\n"
                       {:columns [:id :name]})]
    (is (= "Ada" (:name (rc/row db :csv-person 1))))))

(deftest a-bad-line-says-which-line-and-writes-nothing
  (let [d (err #(csv/insert (rc/create-db) :csv-person
                            "id,name\n1,Ada\nx,Bob\n"))]
    (is (= :unreadable (:relatum/error d)))
    (is (= 3 (:line d)))
    (is (= :id (:column d)))))

(deftest a-short-line-is-rejected
  (is (= :csv-width
         (:relatum/error (err #(csv/insert (rc/create-db) :csv-person "id,name\n1\n"))))))

(deftest export-round-trips
  (let [db (csv/insert (rc/create-db) :csv-person
                       "id,name,balance,active\n1,\"Ada, Countess\",100,true\n2,Grace,,\n")
        text (csv/export db :csv-person)]
    (testing "header in declared column order, rows by primary key"
      (is (= "id,name,balance,active,doubled\n1,\"Ada, Countess\",100.0,true,200.0\n2,Grace,0.0,,0.0\n"
             text)))
    (testing "and it loads back into the same rows"
      (is (= (set (rc/rows db :csv-person))
             (set (rc/rows (csv/insert (rc/create-db) :csv-person text) :csv-person)))))))

(deftest export-a-query
  (let [db (csv/insert (rc/create-db) :csv-person "id,name\n1,Ada\n2,Grace\n")]
    (is (= "name\nAda\nGrace\n"
           (csv/export db [[:from :csv-person] [:select :name]] {:columns [:name] :sort [:name]})))))

(deftest native-csv-edge-cases
  (testing "UTF-8 multibyte text, leading/trailing spaces, scientific floats, 19-digit ints, bool variants"
    (let [text (str "id,name,balance,active\n"
                    "\n"
                    "  +00042 ,\"René, café\", 1.5e2 , YES \n"
                    "-7,\"say \"\"hi\"\"\",-0.0025,no\n"
                    "9223372036854775807,\"\",0.0,TRUE\n"
                    "-9223372036854775808,日本語,3.141592653589793,0\n")
          rows (csv/read-rows :csv-person text)]
      (is (= 4 (count rows)))
      (is (= {:id 42 :name "René, café" :balance 150.0 :active true} (nth rows 0)))
      (is (= {:id -7 :name "say \"hi\"" :balance -0.0025 :active false} (nth rows 1)))
      (is (= {:id 9223372036854775807 :name "" :balance 0.0 :active true} (nth rows 2)))
      (is (= {:id -9223372036854775808 :name "日本語" :balance 3.141592653589793 :active false} (nth rows 3)))))
  (testing "blank lines keep accurate 1-based line numbers in error reports"
    (let [d (err #(csv/read-rows :csv-person "id,name\n\n1,Ada\n\nbad,Bob\n"))]
      (is (= :unreadable (:relatum/error d)))
      (is (= 5 (:line d)))))
  (testing "unterminated quote after newline reports starting quote line"
    (let [d (err #(csv/parse "a,b\n1,\"multi\nline\nunclosed"))]
      (is (= :csv-unterminated-quote (:relatum/error d)))
      (is (= 2 (:line d))))))

(s/create-table :csv-auto-item
  [[:id    :int  :primary :key :auto]
   [:name  :text]
   [:price :real :default 0.0]])

(s/create-table :csv-auto-computed
  [[:id      :int  :primary :key :auto]
   [:name    :text]
   [:price   :real :default 0.0]
   [:doubled :real :as [* :price 2]]])

(deftest control-chars-are-not-whitespace
  (testing "non-whitespace ASCII control chars fail as :unreadable instead of being trimmed"
    (doseq [[label csv-text col]
            [["NUL prefix int"  "id,name,balance,active\n\u000042,Ada,1.0,true\n"   :id]
             ["NUL suffix int"  "id,name,balance,active\n42\u0000,Ada,1.0,true\n"   :id]
             ["ESC prefix int"  "id,name,balance,active\n\u001b42,Ada,1.0,true\n"   :id]
             ["NUL-only real"   "id,name,balance,active\n1,Ada,\u0000,true\n"       :balance]
             ["ESC-only real"   "id,name,balance,active\n1,Ada,\u001b,true\n"       :balance]
             ["SOH prefix bool" "id,name,balance,active\n1,Ada,1.0,\u0001true\n"    :active]
             ["BS-only bool"    "id,name,balance,active\n1,Ada,1.0,\u0008\n"        :active]]]
      (let [d (err #(csv/read-rows :csv-person csv-text))]
        (is (= :unreadable (:relatum/error d)) label)
        (is (= col (:column d)) label)
        (is (= 2 (:line d)) label))))
  (testing "valid ASCII Character/isWhitespace chars still trim on the native path"
    (let [text (str "id,name,balance,active\n"
                    "\t42\f,Ada,\u000b1.5\u001c,\u001f true \u001d\n"
                    "\"\n7\r\",Grace,\"\r\n2.5\t\",\u001efalse\n")
          rows (csv/read-rows :csv-person text)]
      (is (= [{:id 42 :name "Ada" :balance 1.5 :active true}
              {:id 7 :name "Grace" :balance 2.5 :active false}]
             rows)))))

(deftest duplicate-column-names-last-wins
  (testing "duplicate header columns: rightmost blank overwrites earlier value"
    (is (= [{:id 1}]
           (csv/read-rows :csv-person "id,balance,balance\n1,10.0,\n"))))
  (testing "duplicate header columns: invalid shadowed column does not throw"
    (is (= [{:id 1 :balance 20.0}]
           (csv/read-rows :csv-person "id,balance,balance\n1,BAD,20.0\n"))))
  (testing "duplicate :columns option matches duplicate header semantics"
    (is (= [{:id 1}]
           (csv/read-rows :csv-person "1,10.0,\n" {:columns [:id :balance :balance]})))
    (is (= [{:id 1 :balance 20.0}]
           (csv/read-rows :csv-person "1,BAD,20.0\n" {:columns [:id :balance :balance]}))))
  (testing "matches slow path (non-ASCII separator)"
    (is (= [{:id 1}]
           (csv/read-rows :csv-person "id§balance§balance\n1§10.0§\n" {:separator \§})))
    (is (= [{:id 1 :balance 20.0}]
           (csv/read-rows :csv-person "id§balance§balance\n1§BAD§20.0\n" {:separator \§}))))
  (testing "duplicate unknown column still rejected"
    (let [d (err #(csv/read-rows :csv-person "id,bogus,bogus\n1,a,b\n"))]
      (is (= :unknown-column (:relatum/error d)))
      (is (= :bogus (:column d)))
      (is (= 2 (:line d))))))

(deftest separator-nil-and-non-char
  (testing "explicit {:separator nil} defaults to comma across parse, read-rows, write, export"
    (is (= [["a" "b"] ["1" "2"]]
           (csv/parse "a,b\n1,2\n" {:separator nil})))
    (is (= [{:id 1 :name "Ada"}]
           (csv/read-rows :csv-person "id,name\n1,Ada\n" {:separator nil})))
    (is (= "a,b\n1,2\n"
           (csv/write [["a" "b"] [1 2]] {:separator nil})))
    (let [db (csv/insert (rc/create-db) :csv-person "id,name\n1,Ada\n" {:separator nil})]
      (is (= "id,name,balance,active,doubled\n1,Ada,0.0,,0.0\n"
             (csv/export db :csv-person {:separator nil})))))
  (testing "non-ASCII and non-char separators do not crash scan-csv-bytes"
    (is (= [["a" "b"] ["1" "2"]]
           (csv/parse "a§b\n1§2\n" {:separator \§})))
    (is (= [["a,b"]]
           (csv/parse "a,b" {:separator ";"})))))

(deftest header-validation-and-scanner-edge-cases
  (testing "unknown column after valid typed columns throws :unknown-column with :line"
    (let [d (err #(csv/read-rows :csv-person "id,balance,active,nope\n1,10.0,true,x\n"))]
      (is (= :unknown-column (:relatum/error d)))
      (is (= :nope (:column d)))
      (is (= 2 (:line d)))))
  (testing "scanner handles final quoted empty field and blank-only input"
    (is (= [[""]] (csv/parse "\"\"")))
    (is (= [["a" "b"] ["1" "2"]] (csv/parse "a,b\n\n1,2")))
    (is (= [] (csv/parse "\n\n\r\n"))))
  (testing "width check catches mismatch on later row"
    (let [d (err #(csv/read-rows :csv-person "id,name\n1,Ada\n2,Grace,extra\n"))]
      (is (= :csv-width (:relatum/error d)))
      (is (= 3 (:line d)))
      (is (= 2 (:expected d)))
      (is (= 3 (:actual d))))))

(deftest insert-auto-primary-key
  (testing "omitting :auto PK assigns sequential IDs starting at 1"
    (let [db (csv/insert (rc/create-db) :csv-auto-item
                         "name,price\nApple,1.5\nBanana,\n")]
      (is (= {:id 1 :name "Apple" :price 1.5} (rc/row db :csv-auto-item 1)))
      (is (= {:id 2 :name "Banana" :price 0.0} (rc/row db :csv-auto-item 2)))
      (testing "subsequent insert continues from next-id"
        (let [db2 (csv/insert db :csv-auto-item "name,price\nCherry,3.0\n")]
          (is (= {:id 3 :name "Cherry" :price 3.0} (rc/row db2 :csv-auto-item 3)))))))
  (testing "mixed explicit and omitted :auto PKs avoid collisions"
    (let [db (csv/insert (rc/create-db) :csv-auto-item
                         "id,name,price\n5,Cherry,3.0\n,Date,4.0\n2,Elderberry,5.0\n,Fig,6.0\n")]
      (is (= {:id 5 :name "Cherry" :price 3.0} (rc/row db :csv-auto-item 5)))
      (is (= {:id 6 :name "Date" :price 4.0} (rc/row db :csv-auto-item 6)))
      (is (= {:id 2 :name "Elderberry" :price 5.0} (rc/row db :csv-auto-item 2)))
      (is (= {:id 7 :name "Fig" :price 6.0} (rc/row db :csv-auto-item 7)))))
  (testing "bad row in :auto table reports :line and leaves db untouched"
    (let [db0 (rc/create-db)
          d (err #(csv/insert db0 :csv-auto-item
                              "name,price\nApple,1.5\n,2.0\n"))]
      (is (some? (:relatum/error d)))
      (is (= 3 (:line d)))
      (is (empty? (rc/rows db0 :csv-auto-item)))))
  (testing "table with both :auto PK and computed :as column inserts cleanly"
    (let [db (csv/insert (rc/create-db) :csv-auto-computed
                         "name,price\nApple,1.5\nBanana,\n")]
      (is (= {:id 1 :name "Apple" :price 1.5 :doubled 3.0}
             (rc/row db :csv-auto-computed 1)))
      (is (= {:id 2 :name "Banana" :price 0.0 :doubled 0.0}
             (rc/row db :csv-auto-computed 2))))))
