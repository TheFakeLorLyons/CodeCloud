(ns codecloud.languages.scopes-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.languages.scopes :as scopes]))

(deftest scopes-give-the-cloud's-kinds
  (testing "the innermost scope a prefix names decides"
    (is (= :comment (scopes/kind-of ["source.zig" "comment.line.double-slash.zig"])))
    (is (= :constant (scopes/kind-of ["source.zig" "string.quoted.double.zig" "constant.character.escape.zig"])))
    (is (= :string (scopes/kind-of ["source.zig" "string.quoted.double.zig"]))))
  (testing "the longest prefix wins"
    (is (= :keyword (scopes/kind-of ["source.zig" "storage.type.zig"])))
    (is (= :special (scopes/kind-of ["source.zig" "storage.modifier.zig"])))
    (is (= :special (scopes/kind-of ["text.html" "entity.name.tag.html"])))
    (is (= :definition (scopes/kind-of ["source.zig" "entity.name.function.zig"]))))
  (testing "operators stay plain, as does text no prefix names"
    (is (= :text (scopes/kind-of ["source.zig" "keyword.operator.arithmetic.zig"])))
    (is (nil? (scopes/kind-of ["source.zig" "meta.function.zig" "variable.other.zig"]))))
  (testing "a prefix names whole parts of a scope"
    (is (nil? (scopes/kind-of ["source.x" "keywords-list.x"])))))
