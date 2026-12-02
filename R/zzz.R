 
setMethod("plot", signature(x="SECdistrUv", y="missing"), plot.SECdistrUv)
setMethod("plot", signature(x="SECdistrMv", y="missing"), plot.SECdistrMv)
setMethod("plot", signature(x="selm", y="missing"), plot.selm)
setMethod("plot", signature(x="mselm", y="missing"), plot.mselm)
# note: in NAMESPACE, S3method(plot, fitdistr.grouped, plot.fitdistr.grouped)
setMethod("plot", signature(x="SUNdistr", y="missing"), plot.SUNdistr)

#-------------------------------

.onAttach <- function(library, pkg)
{
  # suppressPackageStartupMessages(require("sn", quietly=TRUE))  
  # require("ggplot2")
  # require("grid") # quietly=TRUE)
  if(interactive())
  {
    meta <- packageDescription("gg.sn")
    # packageStartupMessage("Package 'gg.sn', ", meta$Version, " (", meta$Date, ").")
  }
  invisible()
}
