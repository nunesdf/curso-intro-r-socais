

#====================deploys===================================================
#install.packages("yaml")
#install.packages("rsconnect")
library(renv)
library(yaml)
library(rsconnect)
# caso ainda não tenha
renv::activate() # garante renv ativo
renv::status() # veja o que está “fora de sincronia”
renv::snapshot() #snapshot do ambiente

rsconnect::setAccountInfo(name='54b1os-daniel-nunes',
                          token='DA817BB5D4D61F9C7E4DECF1F518C7FD',
                          secret='IuOwq9+qwf8PFH77rk0VbfzdirF1EmXRx28Q2eZL')

rsconnect::writeManifest()

#rsconnect::deployApp(appDir = ".", appName = "curso-intro-r-sociais")
