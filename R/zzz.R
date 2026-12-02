# A small detective to greet people in the console after library(byomkesh).
# Only shown in interactive sessions; silence it with suppressPackageStartupMessages().
.onAttach <- function(libname, pkgname) {
  if (!interactive()) return(invisible())
  art <- c(
    r"(        _______           )",
    r"(     __|_______|__        )",
    r"(       ( o   o )          )",
    r"(       (   >   )    O     )",
    r"(        \_____/    /      )",
    r"(       /|     |\__/       )",
    r"(      / |_____|           )"
  )
  side <- c("",
            paste0("byomkesh ", utils::packageVersion(pkgname)),
            "",
            "Footprints in the mud in the shape of URLs...",
            "the plot thickens. Let's get sleuthing",
            "",
            "?byomkesh to get started")
  packageStartupMessage(paste0("\n", paste0(art, side, collapse = "\n"), "\n"))
}
