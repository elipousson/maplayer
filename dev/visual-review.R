# Visual review of maplayer output with vdiffr snapshots (local only).
#
# The tests live in dev/visual-tests/ (not tests/) because testthat deletes
# snapshots of skipped tests during full-package runs. Snapshots are written to
# dev/visual-tests/_snaps/ and the contact sheet to dev/visual/index.html; both
# are git-ignored.
#
#   source("dev/visual-review.R")   # run the cases, then build the sheet
#
# Set MAPLAYER_VISUAL_RUN=false to only rebuild the sheet. The first run
# creates the baseline; later runs compare against it, and changed cases are
# outlined in red with baseline and current output side by side. To accept the
# current output as the new baseline, delete the changed .svg files (and their
# .new.svg) in dev/visual-tests/_snaps/ and re-run.

if (!identical(Sys.getenv("MAPLAYER_VISUAL_RUN"), "false")) {
  unlink(list.files(
    "dev/visual-tests/_snaps", "\\.new\\.svg$",
    recursive = TRUE, full.names = TRUE
  ))
  # Helpers are sourced by hand: testthat only loads helpers from tests/testthat
  # vdiffr/testthat skip snapshot tests on CRAN unless NOT_CRAN is set
  Sys.setenv(NOT_CRAN = "true", TESTTHAT_PARALLEL = "false")
  pkgload::load_all(".", helpers = FALSE, quiet = TRUE)
  test_env <- new.env(parent = globalenv())
  sys.source("dev/visual-tests/helper-visual.R", envir = test_env)
  testthat::test_dir(
    "dev/visual-tests",
    env = test_env,
    load_helpers = FALSE,
    load_package = "none",
    reporter = "summary",
    stop_on_failure = FALSE
  )
}

snap_root <- "dev/visual-tests/_snaps"
out_dir <- "dev/visual"
unlink(out_dir, recursive = TRUE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

dirs <- list.dirs(snap_root, recursive = FALSE)

cards <- character()
for (d in dirs) {
  group <- basename(d)
  baselines <- sort(list.files(d, pattern = "\\.svg$"))
  baselines <- baselines[!grepl("\\.new\\.svg$", baselines)]
  for (f in baselines) {
    id <- sub("\\.svg$", "", f)
    new_f <- file.path(d, paste0(id, ".new.svg"))
    changed <- file.exists(new_f)
    copy_to <- function(src, suffix) {
      dest <- file.path(out_dir, paste0(group, "__", id, suffix, ".svg"))
      file.copy(src, dest, overwrite = TRUE)
      basename(dest)
    }
    base_img <- copy_to(file.path(d, f), "")
    new_img <- if (changed) copy_to(new_f, ".new")
    cards <- c(cards, sprintf(
      '<figure class="%s"><figcaption>%s / %s %s</figcaption>
       <div class="pair"><div><small>baseline</small><img src="%s" alt="%s baseline"></div>%s</div></figure>',
      if (changed) "changed" else "same", group, id,
      if (changed) "<b>CHANGED</b>" else "",
      base_img, id,
      if (changed) sprintf('<div><small>current</small><img src="%s" alt="%s current"></div>', new_img, id) else ""
    ))
  }
}

html <- c(
  "<!doctype html><meta charset='utf-8'><title>maplayer visual review</title>",
  "<style>body{font-family:sans-serif;margin:1rem}figure{display:inline-block;vertical-align:top;margin:.5rem;padding:.5rem;border:1px solid #ccc}",
  "figure.changed{border:2px solid #c00}.pair{display:flex;gap:.5rem}img{width:340px;background:#fff}figcaption{font-size:.85rem;margin-bottom:.3rem}</style>",
  sprintf("<h1>maplayer visual review</h1><p>%d cases, %d changed.</p>",
          length(cards), sum(grepl("class=\"changed\"", cards))),
  cards
)
writeLines(html, file.path(out_dir, "index.html"))
message("Wrote ", file.path(out_dir, "index.html"))
