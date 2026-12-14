# MNLA Winter Meeting readiness (Feb 10)

Noted 2026-12-14. C-SNaP will be demoed to 100+ people on phones. A load test that day showed the live
site (1 Fargate task, 1 vCPU) slowing to 4-10 s per change at ~100 users. A faster `app.R` (vectorized
filter matching, state files loaded at startup, shared result cache) was deployed the same day as image
`csnap-app:48b65ea-perf`. Retested live: 0.47 s median, 1.6 s worst per change, 1 page 503 in 100 users.
The previous image is still tagged `48b65ea` for rollback. AWS commands for the event-week steps are in
`EVENT-SCALING.md`, which is a local-only file (not in git).

### Soon

- [x] **Commit the `app.R` performance changes.** They were live but uncommitted, so a deploy built from git
  would have brought back the slow version.
- [ ] **Add an ECR lifecycle policy.** (Same as the cleanup item below.) Keep the last 3-5 images, and make sure
  `48b65ea` and `48b65ea-perf` survive until after the event.

### Week of Feb 10

- [ ] **Turn on sticky sessions, then run 2 tasks.** Stickiness must be on first, or polling users get
  bounced between containers and disconnected. Scaling out should also prevent the occasional 503.
  Do it a few days before the talk. Scale back to 1 task afterwards (stickiness can stay on).
- [ ] **Rerun the load test after scaling** (`node loadtest/loadtest.mjs 100 60 6`, local-only script),
  then try the tool on a real phone over cellular.
- [ ] **No deploys on Feb 10.** A deploy replaces the container and disconnects everyone using the tool.

### Optional

- [ ] **CloudWatch alarm for the event day** on ECS CPU and target 5xx errors, so problems during the talk
  get noticed.

# Cleanup TODO

Follow-ups noted on 2026-10-13, after the Climate-Adjusted Provenancing Tool was unpublished.

- [x] **Remove Shiny Server's example apps from the image.** `rocker/shiny` ships demos in `/srv/shiny-server` (`01_hello`, `sample-apps`, ...), and they are publicly reachable, e.g. `https://www.climatesmartnativeplants.org/01_hello/`. Add `RUN rm -rf /srv/shiny-server/*` before the app `COPY` lines in the `Dockerfile`.
- [ ] **Decide whether provenancing is coming back.** If not, delete `shiny-apps/provenancing/`, the commented-out lines in `Dockerfile` and `nginx/conf.d/default.conf`, and its README mentions. Then trim the packages only it needed (next item).
- [ ] **Trim unused R packages and system libraries.** `plant-selection` only loads shiny, dplyr, stringr, shinyWidgets, DT, shinyjs and data.table. `terra`, `geodata`, `gifski`, `AOI` and `climateR` aren't loaded by any app, and neither is the Rust install. `sf`, `leaflet`, `leafpop`, `duckdb` and `DBI` were only used by provenancing. Removing them would shrink the image and speed up builds.
- [ ] **Drop `dependencies=TRUE`.** It also installs every *suggested* package (about 200 extra). Listing the packages the apps actually load is enough.
- [ ] **Clean up the `sf` install line.** `configure.args` only applies to source builds, and sf now installs as a binary, so the flag does nothing.
- [x] **Fix `nginx/html/contact.html`.** It links to `/about.html`, which doesn't exist, and it hardcodes its own header instead of loading `partials/header.html`.
- [ ] **Remove the stray `shiny-apps/provenancing/data/data/` folder.** It holds a copy of plant-selection CSVs that the app never reads. It's local only, since data folders are git-ignored.
- [ ] **Fill in the README deploy placeholders.** The ECR repository is `csnap-app` (us-east-2), and the ECS service is `csnap-service-sorigqkc` in cluster `default`.
- [ ] **Add an ECR lifecycle policy.** The repo has none, so every push leaves the previous ~6 GB image behind untagged. Keeping the last 3-5 images would preserve rollback while capping storage. (Also listed under "Soon" above.)
