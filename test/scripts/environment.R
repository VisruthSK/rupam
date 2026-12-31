packages <- installed.packages()
variables <- Sys.getenv()
relevant <- grepl(
  "^(R_|LC_|LANG|TZ|ARROW|POLARS|RAYON|OMP|NO_COLOR|COLUMNS)",
  names(variables)
)
session <- names(variables) == "R_SESSION_TMPDIR"
writeLines(c(
  R.version.string,
  R.version$platform,
  utils::sessionInfo()$running,
  paste(names(extSoftVersion()), extSoftVersion()),
  Sys.getlocale(),
  Sys.timezone(),
  paste(names(variables), variables)[relevant & !session],
  sort(paste(
    packages[, "Package"],
    packages[, "Version"],
    packages[, "Built"],
    packages[, "LibPath"]
  ))
))
