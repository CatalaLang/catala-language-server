#!/bin/sh
# Writes the index of the failure-screenshots preview: surge serves no
# directory listing, and the step runs on any failure, often before e2e took one.
set -eu
dir=${1:-.extest/screenshots}
mkdir -p "$dir"
cd "$dir"

html() { sed 's/&/\&amp;/g; s/</\&lt;/g; s/>/\&gt;/g; s/"/\&quot;/g'; }
url() { sed 's/%/%25/g; s/ /%20/g; s/"/%22/g; s/#/%23/g; s/?/%3F/g; s/&/%26/g'; }

shots=$(find . -name '*.png' | sed 's|^\./||' | sort)
{
  echo '<!doctype html><meta charset="utf-8"><title>E2E failure screenshots</title>'
  echo '<h1>E2E failure screenshots</h1>'
  if [ -z "$shots" ]; then
    echo '<p>None: the pipeline failed before the end-to-end tests took any.'
  else
    echo "$shots" | while IFS= read -r f; do
      name=$(printf '%s' "$f" | html)
      href=$(printf '%s' "$f" | url | html)
      echo "<h2>$name</h2><a href=\"$href\"><img src=\"$href\" style=\"max-width:100%\"></a>"
    done
  fi
  if [ -n "${CI_PIPELINE_URL:-}" ]; then
    echo "<p><a href=\"$(printf '%s' "$CI_PIPELINE_URL" | html)\">Pipeline</a>"
  fi
} > index.html
