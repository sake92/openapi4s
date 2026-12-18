#!/usr/bin/env bash
# Generates Scala from the official OpenRPC examples, checks it compiles, then runs the end-to-end demo.
set -euo pipefail
cd "$(dirname "$0")"
TUPSON="--dep ba.sake::tupson:0.37.0"
SPECS="petstore:petstore-openrpc simplemath:simple-math-openrpc petstorebyname:params-by-name-petstore-openrpc petstoreexpanded:petstore-expanded-openrpc"

gen() { scala-cli run gen --server=false -q -- "$@" 2>/dev/null; }

echo "### generate (models,client,server)"
rm -rf generated generated-models-only
for s in $SPECS; do gen "specs/${s#*:}.json" generated "${s%%:*}" jsonrpc models,client,server; done

echo "### check: all generated code compiles, server stubs included"
scala-cli compile --server=false $TUPSON generated

echo "### check: models only = tupson case classes, nothing JSON-RPC"
gen specs/petstore-openrpc.json generated-models-only petstore jsonrpc models
scala-cli compile --server=false $TUPSON generated-models-only

echo "### demo: generated models + protocol + clients, servers from demo/servers (filled-in stubs)"
scala-cli run --server=false $TUPSON generated/jsonrpc generated/*/models generated/*/*Method.scala generated/*/client demo
