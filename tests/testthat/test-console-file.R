local_folder <- function(env = parent.frame()) {
  normalizePath(withr::local_tempdir(.local_envir = env))
}

test_that("every kind of snapshot survives being written and read", {
  folder <- local_folder()
  example <- suppose_projection_example()
  found <- list(
    model_world = suppose_model_example("ordinal"),
    model_world = suppose_model_example("conversion"),
    model_world = example$submodel,
    projection = example$projection
  )
  for (i in seq_along(found)) {
    kind <- names(found)[[i]]
    path <- artifact_file(folder, found[[i]])
    file <- read_artifact_file(path, folder, kind)
    expect_identical(file$path, "made.json")
    expect_equal(file$bytes, file.size(file.path(folder, path)))
    expect_identical(
      file$sha256,
      digest::digest(file = file.path(folder, path), algo = "sha256")
    )
    back <- parse_artifact(file$text, kind)
    expect_identical(back$id, found[[i]]$id)
    expect_s3_class(back, artifact_kinds[[kind]]$type)
  }
})

test_that("a path has to stay in the working folder", {
  folder <- local_folder()
  outside <- file.path(dirname(folder), "outside.json")
  writeLines("{}", outside)
  withr::defer(unlink(outside))
  dir.create(file.path(folder, "a"))
  for (path in c(
    outside,
    "../outside.json",
    "a/../../outside.json",
    "a\\..\\..\\outside.json",
    "~/outside.json",
    "C:/outside.json",
    "\\\\server\\outside.json",
    "a\nb.json"
  )) {
    expect_error(
      read_artifact_file(path, folder, "model_world"),
      "path inside the working folder",
      class = "suppose_artifact_path",
      info = path
    )
  }
  expect_error(
    read_artifact_file("a/missing.json", folder, "model_world"),
    "There is no file .*a/missing.json",
    class = "suppose_artifact_path"
  )
  # Two ways to write the same path.
  artifact_file(folder, "{}", "a/b.json")
  expect_identical(
    read_artifact_file("./a//b.json", folder, "model_world")$path,
    "a/b.json"
  )
})

test_that("links, pipes and folders are refused before they are opened", {
  skip_on_os("windows")
  folder <- local_folder()
  outside <- local_folder()
  secret <- file.path(outside, "secret.json")
  writeLines("{\"KEY\": \"secret\"}", secret)
  writeLines("{}", file.path(folder, "real.json"))
  file.symlink(secret, file.path(folder, "file-link.json"))
  file.symlink(outside, file.path(folder, "folder-link"))
  # A link that stays inside is refused as well: where it leads can change.
  file.symlink("real.json", file.path(folder, "inside-link.json"))
  file.link(secret, file.path(folder, "hard-link.json"))
  dir.create(file.path(folder, "folder.json"))
  # Reading a named pipe would wait for ever.
  system2("mkfifo", shQuote(file.path(folder, "pipe.json")))
  local_mocked_bindings(read_bytes = function(...) stop("opened"))
  for (path in c(
    "file-link.json",
    "folder-link/secret.json",
    "inside-link.json",
    "hard-link.json",
    "folder.json",
    "pipe.json"
  )) {
    expect_error(
      read_artifact_file(path, folder, "model_world"),
      class = "suppose_artifact_path",
      info = path
    )
  }
})

test_that("a file that is swapped while it is read is refused", {
  folder <- local_folder()
  writeLines("{}", file.path(folder, "made.json"))
  read <- read_bytes
  local_mocked_bindings(read_bytes = function(path, n) {
    bytes <- read(path, n)
    # Moved away and back, as code would after showing something else here.
    file.rename(path, paste0(path, "x"))
    file.copy(paste0(path, "x"), path)
    bytes
  })
  expect_error(
    read_artifact_file("made.json", folder, "model_world"),
    "changed while",
    class = "suppose_artifact_path"
  )
})

test_that("only plain data of a sensible size is read", {
  folder <- local_folder()
  refused <- function(path, kind = "model_world", pattern = NULL) {
    expect_error(
      read_artifact_file(path, folder, kind),
      pattern,
      class = "suppose_artifact_format"
    )
  }
  saveRDS(1, file.path(folder, "fit.rds"))
  save(folder, file = file.path(folder, "fit.RData"))
  refused("fit.rds", pattern = "opening one can run code")
  refused("fit.RData", pattern = "opening one can run code")
  file.rename(file.path(folder, "fit.rds"), file.path(folder, "fit.json"))
  refused("fit.json", pattern = "UTF-8")
  writeLines("a,b", file.path(folder, "table.csv"))
  refused("table.csv", pattern = "must end in")
  refused("made.json", "observations", "must end in")
  file.create(file.path(folder, "empty.csv"))
  refused("empty.csv", "observations", "not empty")
  writeLines(strrep("a", 5e5), file.path(folder, "long.csv"))
  refused("long.csv", "predictors", "500,000 bytes")
  writeBin(as.raw(c(0x61, 0xff)), file.path(folder, "latin.csv"))
  refused("latin.csv", "observations", "UTF-8")
  # A mark at the start, which some programs add, is not part of the text.
  writeBin(
    c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("a,b\n")),
    file.path(folder, "marked.csv")
  )
  expect_identical(
    read_artifact_file("marked.csv", folder, "observations")$text,
    "a,b\n"
  )
})

test_that("a refusal says how to write the file, and never what it holds", {
  world <- suppose_model_example("linear")
  text <- function(x, ...) as.character(jsonlite::toJSON(plain(x), ...))
  error <- expect_error(
    parse_artifact("{\"KEY\": hunter2}", "model_world"),
    class = "suppose_artifact_format"
  )
  expect_no_match(rlang::cnd_message(error), "hunter2")
  expect_null(error$parent)
  expect_error(
    parse_artifact(strrep("[", 1e5), "model_world"),
    class = "suppose_artifact_format"
  )
  for (other in c("1", "[1, 2]", "{\"type\": \"suppose_projection\"}")) {
    expect_error(
      parse_artifact(other, "model_world"),
      "inspect_model",
      class = "suppose_artifact_format"
    )
  }
  # Four digits are not enough.
  expect_error(
    parse_artifact(text(world), "model_world"),
    "digits = NA",
    class = "suppose_integrity"
  )
  world$title <- "Another title"
  expect_error(
    parse_artifact(
      text(world, digits = NA, null = "null", na = "null"),
      "model_world"
    ),
    class = "suppose_integrity"
  )
  # Sealed again, so that only the checks of the content can refuse it.
  resealed <- function(x) {
    type <- x$type
    x$id <- x$type <- NULL
    text(seal(x, type), digits = NA, null = "null", na = "null")
  }
  world$family <- NULL
  expect_error(
    parse_artifact(resealed(world), "model_world"),
    class = "suppose_error"
  )
  projection <- suppose_projection_example()$projection
  projection$path <- "none"
  error <- expect_error(
    parse_artifact(resealed(projection), "projection"),
    class = "suppose_error"
  )
  expect_null(error$parent)
})
