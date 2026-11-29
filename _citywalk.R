# The book runs its code in copies of citywalk, so the code and output it shows
# are the ones participants get. Each chapter sources this in its setup chunk.
#
# A revision is a branch, like "checkpoint-2", or a step commit named by its
# message, like "finished^{/^November arrives}".

the <- new.env()

# A local clone (set CITYWALK to point somewhere else), or a fresh clone from
# GitHub, as on GitHub Actions
citywalk_repo <- function() {
  local <- Sys.getenv("CITYWALK", path.expand("~/github/njtierney/citywalk"))
  if (dir.exists(file.path(local, ".git"))) {
    return(local)
  }
  clone <- file.path(tempdir(), "citywalk.git")
  if (!dir.exists(clone)) {
    system2(
      "git",
      c(
        "clone",
        "--quiet",
        "--mirror",
        "https://github.com/njtierney/citywalk",
        clone
      )
    )
  }
  clone
}

git_citywalk <- function(...) {
  out <- suppressWarnings(
    # system2() goes through the shell, and step names have spaces
    system2("git", shQuote(c("-C", citywalk_repo(), ...)), stdout = TRUE)
  )
  if (!is.null(attr(out, "status"))) {
    stop("git ", paste(c(...), collapse = " "), " failed", call. = FALSE)
  }
  out
}

# ---- copies to run code in ----

# A fresh copy of a revision, which the chunks after this one run in. It's the
# same as downloading a branch with usethis::use_course()
use_citywalk <- function(rev) {
  dir <- file.path(tempdir(), "citywalk", make.names(rev))
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)
  extract(rev, dir)
  the$rev <- rev
  knitr::opts_knit$set(root.dir = dir)
  invisible(dir)
}

# Make the copy match a later revision, keeping the store and anything else
# that isn't in git. It's the same as making that commit's changes yourself
update_citywalk <- function(rev) {
  dir <- project_dir()
  removed <- setdiff(files_at(the$rev), files_at(rev))
  unlink(file.path(dir, removed))
  extract(rev, dir)
  the$rev <- rev
  invisible(dir)
}

extract <- function(rev, dir) {
  tar <- tempfile(fileext = ".tar")
  git_citywalk("archive", "--format=tar", "-o", tar, rev)
  utils::untar(tar, exdir = dir)
}

files_at <- function(rev) {
  git_citywalk("ls-tree", "-r", "--name-only", rev)
}

project_dir <- function() {
  knitr::opts_knit$get("root.dir")
}

# Change a line in a file in the copy, as you would by hand
edit_project <- function(path, old, new) {
  path <- file.path(project_dir(), path)
  lines <- readLines(path)
  at <- which(lines == old)
  if (length(at) != 1) {
    stop("Expected one line matching: ", old, call. = FALSE)
  }
  writeLines(c(lines[seq_len(at - 1)], new, lines[-seq_len(at)]), path)
}

# Add code to the end of tar_assign() in _targets.R, as you would by typing it
add_to_targets <- function(code) {
  path <- file.path(project_dir(), "_targets.R")
  script <- readLines(path)
  end <- max(grep("^})", script))
  writeLines(
    c(
      script[seq_len(end - 1)],
      "",
      paste0("  ", code),
      script[end:length(script)]
    ),
    path
  )
}

# ---- code to show ----

# A file as it is at a revision. With `until`, only the lines before the first
# line that matches it
citywalk_lines <- function(rev, path, until = NULL) {
  lines <- git_citywalk("show", paste0(rev, ":", path))
  if (!is.null(until)) {
    lines <- lines[seq_len(grep(until, lines)[1] - 1)]
  }
  drop_trailing_blanks(lines)
}

# A file as it is in the copy right now
project_lines <- function(path) {
  readLines(file.path(project_dir(), path))
}

# One function from R/functions.R at a revision, or in the copy, with the
# comment above it
citywalk_function <- function(rev, name) {
  function_lines(citywalk_lines(rev, "R/functions.R"), name)
}

project_function <- function(name) {
  function_lines(project_lines("R/functions.R"), name)
}

function_lines <- function(lines, name) {
  exprs <- parse(text = lines, keep.source = TRUE)
  ref <- attr(exprs, "srcref")[[which(vapply(
    exprs,
    assigns,
    logical(1),
    name
  ))]]
  first <- ref[1]
  while (first > 1 && grepl("^#", lines[first - 1])) {
    first <- first - 1
  }
  lines[first:ref[3]]
}

# One target from _targets.R at a revision, without the indent
citywalk_target <- function(rev, name) {
  lines <- citywalk_lines(rev, "_targets.R")
  exprs <- parse(text = lines, keep.source = TRUE)
  is_assign <- vapply(
    exprs,
    \(x) identical(x[[1]], as.name("tar_assign")),
    logical(1)
  )
  block <- exprs[[which(is_assign)]][[2]]
  refs <- attr(block, "srcref")
  # the first srcref is the opening brace
  at <- which(vapply(as.list(block)[-1], assigns, logical(1), name)) + 1
  sub("^  ", "", lines[refs[[at]][1]:refs[[at]][3]])
}

assigns <- function(x, name) {
  is.call(x) &&
    identical(x[[1]], as.name("<-")) &&
    identical(x[[2]], as.name(name))
}

# One `# ---- name ----` section of a script, without its header
citywalk_section <- function(rev, path, name) {
  lines <- citywalk_lines(rev, path)
  headers <- grep("^# ---- .+ ----$", lines)
  start <- headers[lines[headers] == paste("# ----", name, "----")]
  end <- c(headers, length(lines) + 1)
  end <- end[end > start][1] - 1
  drop_trailing_blanks(lines[(start + 1):end])
}

drop_trailing_blanks <- function(lines) {
  lines[seq_len(max(which(lines != "")))]
}

# A file that isn't R, like a .qmd, as a code block. Use in a chunk with
# `results: asis`
show_file <- function(lines, filename, lang = "markdown") {
  cat(
    sprintf("````{.%s filename=\"%s\"}", lang, filename),
    lines,
    "````",
    sep = "\n"
  )
}

# ---- output ----

# Without what a function prints along the way. tar_visnetwork() prints the
# packages loading as it reads _targets.R, and only the graph is wanted
quietly <- function(expr) {
  invisible(utils::capture.output(out <- expr))
  out
}

# For inline R: a value as inline code, and an hour of the day as "8am"
md_code <- function(x) paste0("\x60", x, "\x60")

am_pm <- function(hour) {
  paste0(ifelse(hour %% 12 == 0, 12, hour %% 12), ifelse(hour < 12, "am", "pm"))
}
