# The fast version of Second Opinion

This branch is made automatically by `.github/workflows/hosted.yaml` on the main branch. It only changes after all tests pass. Don't edit it by hand.

`app.R` starts the app. `lib` holds the statistics packages ready-made, because Posit Connect Cloud runs out of memory when it builds them. `manifest.json` lists the few packages that Connect Cloud installs itself.
