#!/bin/sh
# Compiles cljs/ to dist/reversi/js/app.js. Needs Java and Maven (deps come from Maven Central).
set -e
cd "$(dirname "$0")"
[ -d lib ] || mvn -q dependency:copy-dependencies -DoutputDirectory=lib
java -cp "lib/*:cljs" clojure.main -m cljs.main -O advanced -d out -o dist/reversi/js/app.js -c reversi.core
