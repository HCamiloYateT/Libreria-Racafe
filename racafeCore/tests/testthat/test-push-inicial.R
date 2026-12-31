# Todos los remotos se resuelven a directorios locales. Se bloquea la red.
proyecto_git <- function(envir = parent.frame()) {
  skip_if_not(nzchar(Sys.which("git")))
  root <- withr::local_tempdir(.local_envir = envir)
  dir.create(file.path(root, "proyecto"))
  withr::local_dir(file.path(root, "proyecto"), .local_envir = envir)
  config <- file.path(root, "gitconfig")
  withr::local_envvar(c(GIT_CONFIG_GLOBAL = config, GIT_CONFIG_NOSYSTEM = "1",
    GIT_ALLOW_PROTOCOL = "file", GIT_TERMINAL_PROMPT = "0",
    GIT_AUTHOR_NAME = "Prueba", GIT_AUTHOR_EMAIL = "git@example.org",
    GIT_COMMITTER_NAME = "Prueba", GIT_COMMITTER_EMAIL = "git@example.org"),
    .local_envir = envir)
  remote <- file.path(root, "remoto.git")
  git <- function(...) {
    out <- system2("git", shQuote(c(...)), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(out, "status"))) stop(paste(out, collapse = "\n"))
    out
  }
  git("init", "--bare", "--initial-branch=main", remote)
  url <- "https://github.com/ejemplo/proyecto.git"
  git("config", "--file", config, paste0("url.", remote, ".insteadOf"), url)
  writeLines("ejemplo", "mi archivo.R")
  writeLines("privado.txt", ".gitignore")
  writeLines("local", "privado.txt")
  list(git = git, url = url, remote = remote)
}

test_that("la vista previa y las entradas rechazadas no crean ni cambian archivos", {
  f <- proyecto_git()
  antes <- getwd()
  invisible(capture.output(plan <- PushInicial(f$url, "mi archivo.R")))
  expect_identical(plan$archivos, "mi archivo.R")
  expect_error(PushInicial(f$url, confirmar = TRUE), "Seleccione")
  expect_error(PushInicial(f$url, "mi archivo.R", NA), "confirmar")
  expect_error(PushInicial("https://token@github.com/org/repo"), "URL")
  expect_error(PushInicial(f$url, "../gitconfig", TRUE), "relativas")
  expect_error(PushInicial(f$url, ".", TRUE), "relativas")
  expect_error(PushInicial(f$url, ".Renviron", TRUE), "credenciales")
  expect_error(PushInicial(f$url, "ausente", TRUE), "inexistente")
  withr::with_envvar(c(GIT_INDEX_FILE = "otro"),
    expect_error(PushInicial(f$url, "mi archivo.R", TRUE), "redirigen"))
  expect_error(PushInicial("https://github.com/ejemplo/ausente.git", "mi archivo.R", TRUE), "ls-remote")
  expect_identical(getwd(), antes)
  expect_false(file.exists(".git"))
  expect_equal(readLines(".gitignore"), "privado.txt")
})

test_that("solo se publican archivos seleccionados y el historial creado queda protegido", {
  f <- proyecto_git()
  writeLines("sin seleccionar", "otro.R")
  expect_message(estado <- PushInicial(f$url, "mi archivo.R", TRUE), "publicado")
  expect_identical(estado, 0L)
  expect_equal(f$git("ls-tree", "--name-only", "HEAD"), "mi archivo.R")
  head <- f$git("rev-parse", "HEAD")
  expect_identical(f$git("--git-dir", f$remote, "rev-parse", "main"), head)
  expect_identical(readLines(".gitignore"), "privado.txt")
  expect_error(PushInicial(f$url, "otro.R", TRUE), "repositorio Git")
  dir.create("sub")
  withr::with_dir("sub", expect_error(PushInicial(f$url, confirmar = TRUE), "superior"))
  expect_identical(f$git("rev-parse", "HEAD"), head)
  expect_equal(f$git("config", "--get", "remote.origin.url"), f$url)
  nueva <- file.path(dirname(getwd()), "nueva")
  dir.create(nueva)
  withr::with_dir(nueva, {
    writeLines("otro", "README.md")
    expect_error(PushInicial(f$url, "README.md", TRUE), "vacio")
    expect_false(file.exists(".git"))
  })
  expect_identical(f$git("--git-dir", f$remote, "rev-parse", "main"), head)
})

test_that("un archivo .git de un worktree se conserva", {
  f <- proyecto_git()
  writeLines("gitdir: ../externo", ".git")
  expect_error(PushInicial(f$url, "mi archivo.R", TRUE), "repositorio Git")
  expect_identical(readLines(".git"), "gitdir: ../externo")
})

test_that("un rechazo del remoto conserva el commit y no anuncia exito", {
  f <- proyecto_git()
  f$git("--git-dir", f$remote, "config", "receive.denyCurrentBranch", "refuse")
  f$git("--git-dir", f$remote, "config", "core.bare", "false")
  expect_error(PushInicial(f$url, "mi archivo.R", TRUE), "git push")
  expect_equal(f$git("rev-list", "--count", "HEAD"), "1")
  expect_equal(f$git("ls-remote", f$url), character())
})
