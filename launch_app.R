library(shiny)
library(shinydashboard)
library(readxl)
library(DT)
library(openxlsx)
library(shinyjs)
library(lubridate)
library(DBI)
library(forecast)
library(tseries)
library(lmtest)
library(rugarch)
library(RPostgres)
library(dplyr)
library(tidyr)
library(purrr)
library(shinydashboard)
library(shinyjs)
library(bslib)
library(plotly)
library(corrplot)
library(RColorBrewer)
library(xts)
library(stats)
library(shinyWidgets)
library(reshape2)
library(gt)
library(psych)

source("ui.R")
source("server.R")
source("functions.R")

runApp(
  "D:/MM1/MM1",
  host = "127.0.0.1",
  port = 3838,
  launch.browser = TRUE
)