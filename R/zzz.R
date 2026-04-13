.onAttach <- function(libname, pkgname) {
  packageStartupMessage("fftrees2 v", utils::packageVersion("fftrees2"),
                        " -- Fast-and-Frugal Decision Trees")
}
