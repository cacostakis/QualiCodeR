# Day-to-day: edit files in R/, then run this file (Positron play button, or source it).
# It reloads the package from your files and launches the app, with no reinstall.
pkgload::load_all(".")
run_app()
