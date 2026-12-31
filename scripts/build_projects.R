#!/usr/bin/env Rscript

# Packages
suppressPackageStartupMessages({
  library(jsonlite)
  library(httr)
  library(utils)
})

GITHUB_TOKEN <- Sys.getenv("GITHUB_TOKEN")
if (GITHUB_TOKEN == "") {
  message("NOTE: GITHUB_TOKEN not set. You will be rate-limited (60/hr).")
}
gh_headers <- function() {
  h <- c("Accept" = "application/vnd.github+json", "X-GitHub-Api-Version" = "2022-11-28")
  if (GITHUB_TOKEN != "") h <- c(h, Authorization = paste("Bearer", GITHUB_TOKEN))
  h
}

safe_get <- function(url) {
  resp <- httr::GET(url, httr::add_headers(.headers = gh_headers()), httr::user_agent("masud90-portfolio-builder"))
  list(status = httr::status_code(resp), content = httr::content(resp, as = "text", encoding = "UTF-8"))
}

# Read CSV
projects_path <- "_data/projects.csv"
if (!file.exists(projects_path)) stop("Missing _data/projects.csv")
df <- read.csv(projects_path, stringsAsFactors = FALSE)

meta <- list()

# Values from the last successful run, kept when GitHub cannot be reached
meta_path <- "_data/projects_meta.json"
old_meta <- if (file.exists(meta_path)) jsonlite::fromJSON(meta_path, simplifyVector = FALSE) else list()
old_value <- function(id, field) {
  for (m in old_meta) if (identical(m$id, id) && is.character(m[[field]])) return(m[[field]])
  NA
}

# Version published on CRAN, SSC or GitHub Releases. NA when the lookup fails.
published_version <- function(registry, repo, release_tag) {
  if (identical(registry, "GitHub Releases")) {
    return(if (is.na(release_tag)) NA else sub("^v", "", release_tag))
  }
  if (!registry %in% c("CRAN", "SSC")) return(NA)
  url <- if (registry == "CRAN") {
    sprintf("https://cran.r-project.org/web/packages/%s/DESCRIPTION", repo)
  } else {
    sprintf("http://fmwww.bc.edu/repec/bocode/%s/%s.ado", substr(repo, 1, 1), repo)
  }
  pattern <- if (registry == "CRAN") "^Version:\\s*([0-9][0-9.-]*).*" else "^\\*!\\s*version\\s+([0-9][0-9.]*).*"
  tryCatch({
    resp <- httr::GET(url, httr::user_agent("masud90-portfolio-builder"), httr::timeout(20))
    if (httr::status_code(resp) != 200) stop("HTTP ", httr::status_code(resp))
    lines <- strsplit(httr::content(resp, as = "text", encoding = "UTF-8"), "\r?\n")[[1]]
    hit <- grep(pattern, lines, value = TRUE)
    if (!length(hit)) stop("no version line found")
    sub(pattern, "\\1", hit[1])
  }, error = function(e) {
    message(sprintf("WARNING: %s version lookup for %s failed: %s", registry, repo, conditionMessage(e)))
    NA
  })
}

# READMEs use paths that only work on GitHub. Point images at the raw files and links at the repository.
absolute_paths <- function(md, raw_base, page_base) {
  relative <- "(?!https?:|//|/|#|mailto:|data:)(?:\\./)?"
  md <- gsub(paste0("(<img[^>]*\\ssrc=\")", relative), paste0("\\1", raw_base, "/"), md, perl = TRUE)
  md <- gsub(paste0("(!\\[[^\\]]*\\]\\()", relative), paste0("\\1", raw_base, "/"), md, perl = TRUE)
  gsub(paste0("((?<!!)\\[[^\\[\\]]*\\]\\(|\\)\\]\\()", relative, "(?=[A-Za-z0-9_.-]+[)/])"), paste0("\\1", page_base, "/"), md, perl = TRUE)
}

for (i in seq_len(nrow(df))) {
  row <- df[i,]
  id <- row$id
  owner <- row$repo_owner
  repo  <- row$repo_name

  message(sprintf("Processing %s/%s (%s)", owner, repo, id))

  # 1) Latest release
  release_date <- NA
  release_tag <- NA
  url_rel <- sprintf("https://api.github.com/repos/%s/%s/releases/latest", owner, repo)
  r_rel <- safe_get(url_rel)
  if (!r_rel$status %in% c(200, 404)) message(sprintf("WARNING: release lookup for %s returned HTTP %s", id, r_rel$status))
  if (r_rel$status == 200) {
    j <- jsonlite::fromJSON(r_rel$content)
    release_date <- j$published_at
    release_tag <- j$tag_name
  }

  # 2) Fallback: latest commit
  commit_date <- NA
  if (is.na(release_date)) {
    url_comm <- sprintf("https://api.github.com/repos/%s/%s/commits?per_page=1", owner, repo)
    r_comm <- safe_get(url_comm)
    if (r_comm$status == 200) {
      j <- jsonlite::fromJSON(r_comm$content)
      if (length(j) >= 1) {
        commit_date <- j$commit$author$date[[1]]
      }
    }
  }

  if (is.na(release_date) && is.na(commit_date)) {
    release_date <- old_value(id, "last_release_date")
    commit_date <- old_value(id, "latest_commit_date")
  }

  version <- published_version(row$registry, repo, release_tag)
  if (is.na(version)) version <- old_value(id, "version")

  # 3) Project page. Rows with detail_page = FALSE link to their own homepage, so no page is generated
  wants_page <- !identical(toupper(as.character(row$detail_page)), "FALSE")

  if (wants_page) {
  # README (raw)
  readme_md <- NULL
  url_readme <- sprintf("https://api.github.com/repos/%s/%s/readme", owner, repo)
  r_rm <- safe_get(url_readme)
  if (r_rm$status == 200) {
    j <- jsonlite::fromJSON(r_rm$content)
    download_url <- j$download_url
    if (!is.null(download_url) && nzchar(download_url)) {
      r_raw <- httr::GET(download_url, httr::user_agent("masud90-portfolio-builder"))
      if (httr::status_code(r_raw) == 200) {
        readme_md <- httr::content(r_raw, as = "text", encoding = "UTF-8")
        readme_md <- absolute_paths(readme_md, dirname(download_url), dirname(j$html_url))
      }
    }
  }

  # 4) Write per-project page with README body
  dir.create(file.path("projects", id), showWarnings = FALSE, recursive = TRUE)
  front <- c(
    "---",
    "layout: project",
    paste0("title: \"", row$title, "\""),
    paste0("repo_url: \"", row$repo_url, "\""),
    "section: \"Open-Source\"",
    "---",
    ""
  )
  body <- if (!is.null(readme_md)) readme_md else "README not available yet."
  page_path <- file.path("projects", id, "index.md")
  if (is.null(readme_md) && file.exists(page_path)) {
    message(sprintf("WARNING: README for %s unavailable (HTTP %s); keeping the existing page", id, r_rm$status))
  } else {
    writeLines(c(front, body), con = page_path)
  }
  }

  # 5) Build meta record
  meta[[length(meta) + 1]] <- list(
    id = id,
    last_release_date = if (!is.na(release_date)) release_date else NULL,
    latest_commit_date = if (!is.na(commit_date)) commit_date else NULL,
    version = if (!is.na(version)) version else NULL
  )
}

# 6) Write meta JSON for Jekyll data
dir.create("_data", showWarnings = FALSE)
writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), "_data/projects_meta.json")

message("Done. Wrote _data/projects_meta.json and project pages.")
