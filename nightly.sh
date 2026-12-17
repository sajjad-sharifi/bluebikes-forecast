#!/bin/zsh
# nightly.sh
# Forecasts tomorrow, then publishes the public dashboard to GitHub Pages.
# Run every night by launchd (com.shaar.bluebikes-forecast.plist).

export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin"
cd /Users/sajjadsharifi/projects/bluebikes-forecast || exit 1

echo "---- $(date '+%Y-%m-%d %H:%M') ----"

/Library/Frameworks/R.framework/Resources/bin/Rscript R/08_predict_tomorrow.R || {
  echo "Forecast failed, nothing published"
  exit 1
}

# Bring in any edits made on GitHub, then publish only the public page
git pull --rebase --autostash --quiet || echo "Pull failed, trying to publish anyway"
git add docs/index.html docs/.nojekyll

if git diff --cached --quiet; then
  echo "No change to publish"
  exit 0
fi

git commit --quiet -m "Forecast for $(date -v+1d '+%Y-%m-%d')"
if git push --quiet; then
  echo "Published"
else
  echo "Push failed"
  exit 1
fi
