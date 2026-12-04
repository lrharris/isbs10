#Load library
library(rsconnect)

#Create ConnectCloud account and connect to it
#connectCloudUser()

#Deploy the app
rsconnect::deployApp(
  appDir = "shiny_app/",
  appTitle = "beach_biodiversity",
  appMode = "shiny",
  launch.browser = TRUE
)
