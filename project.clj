(defproject com.github.engelberg/mister-rogers "1.0.1-SNAPSHOT"
  :description "Declarative local neighborhood search for Clojure, built on JAMES"
  :url "https://github.com/Engelberg/mister-rogers"
  :license {:name "Eclipse Public License"
            :url "http://www.eclipse.org/legal/epl-v10.html"}
  :dependencies [[org.clojure/clojure "1.12.8"]
                 [org.jamesframework/james-core "1.2"]]
  :source-paths ["src/clj"]
  :java-source-paths ["src/java"]
  :javac-options ["--release" "8"]
  :prep-tasks ["javac" "compile"]
  :jvm-opts ^:replace ["-server"]
  :profiles {:dev {:source-paths ["examples"]
                   :dependencies [[org.slf4j/slf4j-nop "1.7.36"]
                                  [org.clojure/tools.reader "1.5.0"]
                                  [org.clojure/data.csv "1.1.0"]
                                  [rolling-stones "2.1.0"]]}})
