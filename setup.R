# Installerer de pakker, appen bruger, hvis de mangler. Kræver internet første gang.
# Køres af setup_mac.command og setup_windows.bat (dobbeltklik), eller i RStudio med "Source".
# Startfilerne (start_mac.command, start_windows.bat) installerer aldrig noget.
pakker <- c("shiny", "bslib")
mangler <- pakker[!vapply(pakker, requireNamespace, logical(1), quietly = TRUE)]
if (length(mangler) > 0) {
  # Kan R ikke skrive i sin egen pakkemappe (fx C:\Program Files\R), bruges en personlig mappe.
  lib <- .libPaths()[1]
  if (file.access(lib, 2) != 0) {
    lib <- Sys.getenv("R_LIBS_USER")
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  message("Installerer: ", paste(mangler, collapse = ", "), " (kun første gang, kræver internet)")
  install.packages(mangler, lib = lib, repos = "https://cloud.r-project.org")
  still <- mangler[!vapply(mangler, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still) > 0) stop("Kunne ikke installere: ", paste(still, collapse = ", "), ". Er du på internettet?")
}
