# Install the rnx2rtkp program built by Makevars into the package's bin/
exe <- if (WINDOWS) "rnx2rtkp.exe" else "rnx2rtkp"
dest <- file.path(R_PACKAGE_DIR, "bin")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
if (!file.copy(exe, dest, overwrite = TRUE)) stop("Could not install ", exe)
Sys.chmod(file.path(dest, exe), "755")
