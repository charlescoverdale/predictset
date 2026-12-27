# Help pages of the package under test. Run from source, find.package() gives the
# source folder, which has man/ and no compiled help, so tools::Rd_db(package = )
# stops with "installed help of package is corrupt".
help_db <- function(package) {
  dir <- find.package(package)
  if (dir.exists(file.path(dir, "man"))) {
    tools::Rd_db(dir = dir)
  } else {
    tools::Rd_db(package)
  }
}
