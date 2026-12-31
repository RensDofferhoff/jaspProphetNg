#' Module descriptor for `jaspProphetNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name     = "jaspProphetNg",
  version  = "0.1.0",
  analyses = list(
    Prophet = Prophet
  )
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
