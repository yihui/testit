# clean up the temp library created in test_pkg() at the end of the R session
.onLoad = function(libname, pkgname) {
  reg.finalizer(.env, function(e) {
    if (is.null(e$lib_new)) return()
    cleanup_lib(e$lib_new)
    cleanup_msg(e$lib_new)
    if (!is.null(e$lib_old)) .libPaths(e$lib_old)
  }, onexit = TRUE)
}
