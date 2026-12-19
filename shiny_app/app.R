# College Football Bowl Prediction HUB
# Stage 9B - standalone local Shiny entry point (initial unscored snapshot).
# Launch with shiny::runApp("shiny_app") from the project root.
# No raw data, model objects, credentials, live requests, refits or scoring.
local({
  required <- c("shiny","bslib","htmltools","DT","plotly","digest")
  missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) stop("Install required packages first: ",paste(missing,collapse=", "),call.=FALSE)
  if(!file.exists("R/dashboard.R")||!file.exists("www/dashboard.css"))
    stop("Start from the shiny_app directory using shiny::runApp('shiny_app'). Check the delivered files.",call.=FALSE)
  dashboard <- source("R/dashboard.R",local=new.env(parent=baseenv()))$value
  dashboard$create_app(".")
})
