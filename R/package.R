## R CMD check workaround
dummy_r6 <- function() R6::R6Class

clients <- NULL
client_dirs <- new.env(parent = emptyenv())

## We save this as an RDS, so it can be loaded quickly
.onLoad <- function(libname, pkgname) {
  err$onload_hook()

  # Register methods on load as hacky work-around for pak double registration
  registerS3method("format", "callr_status_error", format.callr_status_error)
  registerS3method("print", "callr_status_error", print.callr_status_error)
  clients <<- asNamespace("processx")$client
  client_env$`__callr_data__`$pxdir <- system.file(package = "processx")
}

prepare_client_files <- function() {
  tmpdir <- normalizePath(callr_tempdir(), winslash = "/", mustWork = TRUE)
  client_dir <- client_dirs[[tmpdir]]
  if (is.null(client_dir)) {
    client_dir <- tempfile("callr-", tmpdir = tmpdir)
    client_dirs[[tmpdir]] <- client_dir
  }
  sofiles <- get_client_files(client_dir)
  env_file <- file.path(client_dir, "env.rds")
  for (aa in names(sofiles)) {
    fn <- sofiles[[aa]]
    if (!file.exists(fn)) {
      dir.create(dirname(fn), recursive = TRUE)
      writeBin(clients[[aa]]$bytes, fn)
    }
  }

  if (!file.exists(env_file)) {
    client_env$`__callr_data__`$sofile <- sofiles
    saveRDS(client_env, file = env_file, version = 2, compress = FALSE)
  }
  env_file
}

get_client_files <- function(client_dir) {
  archs <- ls(clients)
  vapply(
    archs,
    function(aa) {
      hash <- substr(clients[[aa]]$md5, 1, 7)

      # Filename must be `client.ext` so that `dyn.load()` can find
      # the init function
      file.path(
        client_dir,
        sub("arch-", "", aa), # Might be empty
        hash,
        paste0("client", .Platform$dynlib.ext)
      )
    },
    character(1)
  )
}

.onUnload <- function(libpath) {
  paths <- unlist(as.list(client_dirs), use.names = FALSE)
  if (length(paths)) {
    unlink(paths, recursive = TRUE, force = TRUE)
  }
}
