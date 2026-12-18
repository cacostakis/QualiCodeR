# ---------------------------------------------------------------------------------------
# KEEP THE COMPUTER AWAKE WHILE THE AI WORKS.
#
# A run can take a long time. If the computer goes to sleep in the middle, the browser page loses its connection to the app
# (the page goes grey) and the request to the model is counted as timed out when the computer wakes. So while a run is going
# the app asks the computer not to sleep, and lets go when the run is over (or when R is closed).
#   Windows: a small hidden PowerShell script holds "system required" until a flag file is deleted.
#   Mac:     caffeinate does the same.
# It does not stop the screen from turning off, and a laptop whose lid is closed may still sleep.
# qc_awake_start() returns a handle; give it to qc_awake_stop(). Anything that goes wrong is ignored: the run goes on.
# ---------------------------------------------------------------------------------------

qc_awake_start <- function(input = NULL) {
  if (!is.null(input) && isFALSE(input$ai_awake)) return(NULL)             # the user ticked it off
  tryCatch({
    flag <- tempfile("qc_awake_"); writeLines("on", flag)
    pid  <- Sys.getpid()
    sysname <- Sys.info()[["sysname"]]
    if (identical(sysname, "Windows")) {
      script <- tempfile("qc_awake_", fileext = ".ps1")
      writeLines(c(
        "param([string]$flag, [int]$parent)",
        "Add-Type -Namespace W -Name K -MemberDefinition '[DllImport(\"kernel32.dll\")] public static extern uint SetThreadExecutionState(uint f);'",
        "while ((Test-Path $flag) -and (Get-Process -Id $parent -ErrorAction SilentlyContinue)) {",
        "  [W.K]::SetThreadExecutionState(0x80000001) | Out-Null",      # ES_CONTINUOUS + ES_SYSTEM_REQUIRED
        "  Start-Sleep -Seconds 5",
        "}",
        "[W.K]::SetThreadExecutionState(0x80000000) | Out-Null"), script)
      system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-WindowStyle", "Hidden", "-File", shQuote(script),
                              "-flag", shQuote(flag), "-parent", pid), wait = FALSE, stdout = FALSE, stderr = FALSE)
      list(flag = flag, script = script)
    } else if (identical(sysname, "Darwin")) {
      system2("sh", c("-c", shQuote(sprintf("caffeinate -i sh -c 'while [ -e %s ] && kill -0 %d 2>/dev/null; do sleep 5; done'", flag, pid))),
              wait = FALSE, stdout = FALSE, stderr = FALSE)
      list(flag = flag)
    } else list(flag = flag)
  }, error = function(e) NULL)
}

qc_awake_stop <- function(handle) {
  if (is.null(handle)) return(invisible())
  try(unlink(c(handle$flag, handle$script)), silent = TRUE)                  # the script sees the flag is gone and lets go
  invisible()
}
