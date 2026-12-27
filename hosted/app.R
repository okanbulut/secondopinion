# The fast version of the website, for a server such as Posit Connect Cloud.
# It runs the same app as the private version, but R runs on the server.
if (FALSE) {
  # Named here so that rsconnect lists them in manifest.json.
  library(psych); library(GPArotation); library(ltm); library(lavaan); library(semTools)
  library(MBESS); library(rsem); library(coefficientalpha); library(haven)
  library(sem); library(OpenMx); library(EFAtools); library(mirt); library(TAM); library(eRm)
}
library(shiny)
library(secondopinion)

# Visitors share one small server, so psych should not start extra copies of R.
options(mc.cores = 1)
# Makes the page say that files are sent to a server.
options(secondopinion.where = "server")
shinyAppDir(system.file("app", package = "secondopinion"))
