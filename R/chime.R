# ---------------------------------------------------------------------------------------
# A SHORT SOUND WHEN AN AI JOB FINISHES (training batch, full-text run, finding interview questions).
#
# The sound is played by the browser (see the 'qc_chime' handler in inst/www/qcoder.js), so it comes from the
# computer you are looking at. It can be switched off with the tick box on the AI page ("Play a sound ...").
# ---------------------------------------------------------------------------------------
qc_chime <- function(session, input) {
  if (isFALSE(input$ai_sound)) return(invisible())               # the tick box is ticked unless the user unticked it
  session$sendCustomMessage("qc_chime", list())
  invisible()
}
