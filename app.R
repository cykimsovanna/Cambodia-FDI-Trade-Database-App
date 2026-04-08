unlink("site_khm_map", recursive = TRUE)   # Optional: clean old export

shinylive::export(
  appdir = ".",               # The app is in the current directory
  destdir = "site_khm_map"     # NOT outputdir! Use destdir
)

httpuv::runStaticServer("site_khm_map")     # Serve it locally
