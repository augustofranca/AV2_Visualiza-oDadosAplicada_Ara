# Prova dos quatro cafés
# Na raiz do projeto: shiny::runApp()
#
# Os arquivos de R/ são carregados daqui, em ordem.
# R/_disable_autoload.r impede o Shiny de lê-los de novo.
#
# global.R   pacotes, tema, dados e módulos
# ui.R       casca bs4Dash: menu, abas e filtros
# server.R   recorte único, usado por todas as abas
# R/01_tema.R      lê a paleta de www/custom.css e monta o tema
# R/02_dados.R     coffee_survey.csv com rótulos em português
# R/03_graficos.R  gráficos reutilizados pelas abas
# R/mod_*.R        uma aba por arquivo
# www/custom.css   visuais: é aqui que a cor e a tipografia se editam

library(shiny)
library(bs4Dash)
library(dplyr)
library(tidyr)
library(forcats)
library(ggplot2)
library(readr)
library(stringr)
library(fresh)

source("R/01_tema.R", encoding = "UTF-8")
source("R/02_dados.R", encoding = "UTF-8")
source("R/03_graficos.R", encoding = "UTF-8")
source("R/mod_panorama.R", encoding = "UTF-8")
source("R/mod_cafes.R", encoding = "UTF-8")
source("R/mod_habitos.R", encoding = "UTF-8")
source("R/mod_perfil.R", encoding = "UTF-8")
source("R/mod_metodologia.R", encoding = "UTF-8")
