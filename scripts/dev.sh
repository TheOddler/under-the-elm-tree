elm="npx --yes elm-watch@beta hot"
css="sass --watch css/main.scss static/main.css"

parallel --line-buffer \
  --tagstring "{1}" --xapply {2} ::: "🌳" "🎨" \
  ::: "$elm" "$css"
