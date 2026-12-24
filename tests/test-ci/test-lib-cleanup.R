# test_pkg() installs the package to a temp library and loads it; the library
# must be deleted at the end of the R session even if it has a loaded DLL
# (which cannot be deleted on Windows before it is unloaded)

assert('test_pkg() removes its temp library when the package has compiled code', {
  pkg = 'testitdll'
  path = file.path(tempfile(), pkg)
  dir.create(file.path(path, 'R'), recursive = TRUE)
  dir.create(file.path(path, 'src'))
  dir.create(file.path(path, 'tests', 'testit'), recursive = TRUE)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)
  writeLines(c(
    paste('Package:', pkg), 'Version: 0.0.1', 'Title: T', 'Description: T.',
    'License: MIT'
  ), file.path(path, 'DESCRIPTION'))
  writeLines(c(
    sprintf('useDynLib(%s, .registration = TRUE)', pkg), 'export(answer)'
  ), file.path(path, 'NAMESPACE'))
  writeLines(
    sprintf("answer = function() .Call('c_answer', PACKAGE = '%s')", pkg),
    file.path(path, 'R', 'a.R')
  )
  writeLines(c(
    '#include <Rinternals.h>', '#include <R_ext/Rdynload.h>',
    'SEXP answer(void) { return ScalarInteger(42); }',
    'static const R_CallMethodDef calls[] = {',
    '  {"c_answer", (DL_FUNC) &answer, 0}, {NULL, NULL, 0}', '};',
    sprintf('void R_init_%s(DllInfo *dll) {', pkg),
    '  R_registerRoutines(dll, NULL, calls, NULL, NULL);', '}'
  ), file.path(path, 'src', 'init.c'))
  writeLines(c(
    "assert('the DLL is loaded', {", '  (answer() %==% 42L)', '})'
  ), file.path(path, 'tests', 'testit', 'test-answer.R'))

  # run test_pkg() in a fresh R session (with the temp dir set to a known
  # place), in which the package is installed to a temp library
  tmp = tempfile(); dir.create(tmp)
  env = c(
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), TMPDIR = tmp
  )
  old = Sys.getenv(names(env), NA)
  do.call(Sys.setenv, as.list(env))
  owd = setwd(path)
  out = system2(
    file.path(R.home('bin'), 'Rscript'), c('-e', shQuote(paste(
      'Sys.unsetenv(c("_R_CHECK_PACKAGE_NAME_", "R_COVR"));',
      'library(testit); test_pkg("testitdll")'
    ))), stdout = TRUE, stderr = TRUE
  )
  setwd(owd)
  for (i in names(old)) {
    if (is.na(old[[i]])) Sys.unsetenv(i) else do.call(Sys.setenv, as.list(old[i]))
  }
  left = list.files(tmp, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)
  # show the output of the child process if anything is left
  if (length(left)) cat(out, '', 'Files left:', left, sep = '\n')
  (is.null(attr(out, 'status')))
  (length(grep('^Cleaned up ', out)) %==% 1L)
  (left %==% character())
  unlink(tmp, recursive = TRUE, force = TRUE)
})
