#!/bin/bash
# Demo film: igvShinyChat answered by a local model. Needs a running OpenAI-compatible server:
#   LLM_BASE_URL=http://127.0.0.1:8096/v1 LLM_MODEL=qwen4 LC_FILM=<lc-film.py> dev/film/nagraj.sh <output dir> [--shots]
# LC_FILM is a Playwright + Brave + ffmpeg film recorder (not public yet). The answers are the model's own,
# so watch every take before publishing it. Keep the mp4 out of git.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
OUT=${1:?usage: nagraj.sh <output dir>}; shift
FILM=${LC_FILM:?set LC_FILM to the path of lc-film.py}
: "${LLM_BASE_URL:?}" "${LLM_MODEL:?}"
PORT=${PORT:-8098}
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd)
curl -sf -o /dev/null "$LLM_BASE_URL/models" || { echo "no model server at $LLM_BASE_URL" >&2; exit 1; }
Rscript -e "shiny::runApp('$HERE/app.R', port = $PORT, launch.browser = FALSE)" > "$OUT/app.log" 2>&1 & APP=$!
trap 'kill $APP 2>/dev/null' EXIT
for _ in $(seq 60); do curl -s -o /dev/null "http://127.0.0.1:$PORT" && break; sleep 0.5; done
kill -0 $APP 2>/dev/null || { cat "$OUT/app.log" >&2; exit 1; }
uv run --no-project "$FILM" "$HERE/scenario.json" "$OUT" --var "base=http://127.0.0.1:$PORT" \
  --var "film=$HERE" --var "out=$OUT" "$@"
