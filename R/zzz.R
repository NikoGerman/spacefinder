# The C code is loaded here and not with `useDynLib()`, because the package also has to
# work without it, see the script `configure` and `enclose_points()`.
.onLoad <- function(libname, pkgname) {
  dll <- tryCatch(library.dynam("spacefinder", pkgname, libname), error = function(e) {
    # `devtools::load_all()` leaves the library in src/, which an installed package
    # does not have
    file <- file.path(
      getNamespaceInfo(pkgname, "path"), "src", paste0("spacefinder", .Platform$dynlib.ext)
    )
    if (file.exists(file)) dyn.load(file)
  })
  if (!is.null(dll)) {
    routine <- getDLLRegisteredRoutines(dll)$.Call$C_enclose_points
    solver$compiled <- function(...) .Call(routine, ...)
  }
}

.onAttach <- function(libname, pkgname) {
  if (is.null(solver$compiled)) {
    packageStartupMessage(
      "The C code of spacefinder was not compiled during the installation. Ellipsoids and ",
      "parallelotopes are learned with the slower solver in R instead. For the fast one, ",
      "install a C compiler and then spacefinder again."
    )
  }
}

.onUnload <- function(libpath) {
  # With `devtools::load_all()` the first call does nothing, without an error. The old
  # library must go, or changes of the C code would have no effect.
  tryCatch(library.dynam.unload("spacefinder", libpath), error = function(e) NULL)
  dll <- getLoadedDLLs()[["spacefinder"]]
  if (!is.null(dll)) dyn.unload(dll[["path"]])
}
