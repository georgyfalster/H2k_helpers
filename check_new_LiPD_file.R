## ----------------------------------------------------------------------------
##
## This script reads in a LiPD file and prints a basic summary of the contents 
## Intended as a first-pass check of a freshly-made .lpd file to make sure everything
## looks more or less as it should.
## 
## If you run into any troubles, email georgina.falster@adelaide.edu.au
##
## ----------------------------------------------------------------------------

# =============================================================================
# install packages if necessary
# =============================================================================

# ---------------------
# lipdR - see here for more details https://nickmckay.org/lipdR/index.html
# ---------------------

# install.packages("remotes")
# remotes::install_github("nickmckay/lipdR")

# ---------------------
# geoChronR - see here for more details https://nickmckay.org/GeoChronR/ 
# ---------------------

# install.packages("remotes")
# remotes::install_github("nickmckay/geoChronR")

# =============================================================================
# load packages
# =============================================================================

{
  library(magrittr)
  library(tidyverse)
  library(lipdR)
  library(geoChronR)
}

# =============================================================================
# read in this edited version of a geoChronR summary plotting function
# =============================================================================

plotSummaryH2k <- function (L, paleo.age.var = "age", paleo.data.var = NA, chron.number = NA, 
                            paleo.meas.num = NA, dot.size = 5, 
                            summary.font.size = 10, text.width = 400/summary.font.size, 
                            legend.position = c(0.7, 0.3), ...) 
{
  if (is.list(L)) {
    if (is.null(L$dataSetName)) {
      stop("This is either not a single LiPD object, or it has no dataSetName. plotSummary requires a single LiPD object as input")
    }
  }
  else {
    stop("plotSummary requires a single LiPD object as input")
  }
  map <- mapLipd(L, extend.range = 4, map.type = "line")
  if (any(is.na(paleo.age.var))) {
    print("What should we plot on the X-axis?")
    print("We'll look for age or year...")
    age = selectData(L, var.name = "age", alt.names = "year", 
                     meas.table.num = paleo.meas.num)
  }
  else {
    age = selectData(L, var.name = paleo.age.var, meas.table.num = paleo.meas.num)
  }
  if (any(is.na(paleo.data.var))) {
    print("What should we plot on the Y-axis?")
    variable = selectData(L, meas.table.num = paleo.meas.num)
  }
  else {
    variable = selectData(L, var.name = paleo.data.var, meas.table.num = paleo.meas.num)
  }
  paleoPlot = plotLine(X = age, Y = variable)
  paleoPlot = paleoPlot + ggtitle(paste("PaleoData:", variable$variableName))
  
  lay = rbind(c(3, 3, 3), c(1, 2, 2))
  
  if (!is.null(L$pub[[1]]$citation)) {
    citation <- L$pub[[1]]$citation
  }
  else {
    authors <- L$pub[[1]]$author
    if (is.list(authors)) {
      authors <- unlist(authors)
    }
    year <- L$pub[[1]]$year
    if (is.null(year)) {
      year <- L$pub[[1]]$pubYear
    }
    title <- L$pub[[1]]$title
    journal <- L$pub[[1]]$journal
    volume <- L$pub[[1]]$volume
    pages <- L$pub[[1]]$pages
    citation <- paste0(authors, " (", as.character(year), 
                       "). ", title, ". ", journal, " ", as.character(volume), 
                       ", ", pages, ".")
  }
  citation <- paste(strwrap(citation, width = text.width, simplify = FALSE)[[1]], 
                    collapse = "\n          ")
  dataSetText = paste("DataSetName:", L$dataSetName, "\nArchive Type: ", 
                      L$archiveType, "\nCitation:", citation)
  summaryText = grid::grobTree(grid::rectGrob(gp = grid::gpar(fill = 1, 
                                                              alpha = 0.1)), grid::textGrob(x = unit(0.03, "npc"), 
                                                                                            y = unit(0.5, "npc"), dataSetText, just = "left", check.overlap = FALSE, 
                                                                                            gp = grid::gpar(fontfamily = "mono", fontsize = summary.font.size)))
  summary = gridExtra::grid.arrange(grobs = list(summaryText, map, paleoPlot),layout_matrix = lay)
  return(summary)
}


# =============================================================================
# read in your LiPD file (xxxx.lpd)
# =============================================================================

# update filepath as necessary

L <- readLipd("C:/Users/georg/Dropbox/~work/PAGES/Hydroclimate2k/LiPDs/LakeEdward.Russell.2003.lpd")

# =============================================================================
# print a text summary of your LiPD file
# =============================================================================

# note that you will get an error here if you did not enter an elevation when you made the LiPD!
# if that is the case, a simple hack is to enter a dummy value as per the below - this won't change the actual file

# uncomment and run the below line if necessary

# L$geo$elevation <- 10

summary(L)

# =============================================================================
# make (automated) plot summaries of your LiPD file
# =============================================================================

# this is a handy function from geoChronR.
# depending on how many variables and measurements tables you entered, this function may ask you for more information
# you can plot each variable of each measurement table in turn by returning the appropriate answers to the queries
# you might have to chose the measurement table twice in a row(!)

plotSummaryH2k(L)

# you can also specify the measurement tables.
# This is only relevant if your LiPD has multiple measurement tables i.e., sets of measurements made at different resolutions
plotSummaryH2k(L, paleo.meas.num = 1)
plotSummaryH2k(L, paleo.meas.num = 2)

# if you entered age in BP and CE, you can specify which of these you show
# you can tell which is which from the text summary you printed above
# in this particular LiPD, the age in years AD is called 'age.1' (which ends up as 'age-1')
plotSummaryH2k(L, paleo.meas.num = 1, paleo.age.var = "age-1")
