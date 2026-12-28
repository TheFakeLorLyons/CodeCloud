(ns codecloud.languages.cpp.read
  "C++ is read and linked with C, whose headers it shares."
  (:require [codecloud.languages.c.read :as c]))

(def adapter {:read (partial c/read-file :cpp)})
