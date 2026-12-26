#!/bin/bash
# What the film's first page shows: the machine and the model that answers.
set -euo pipefail
echo "machine  $(sysctl -n machdep.cpu.brand_string), $(($(sysctl -n hw.memsize) / 1073741824)) GB"
echo "server   llama.cpp at ${LLM_BASE_URL:?}"
echo "model    $(curl -sf "$LLM_BASE_URL/models" | python3 -c 'import json,os,sys; print(os.path.basename(json.load(sys.stdin)["data"][0]["id"]))')"
