#
# This is a Shiny web application. You can run the application by clicking the 'Run App' button above.
#

# packages and data ----

suppressPackageStartupMessages(library(tidyverse))
library(shiny)
library(sf)
library(leaflet)
library(here)
library(ggrepel)



oiseaux <- readRDS(here("data/oiseaux.rds")) %>%
  filter(!str_detect(famille, "Columbidae"))

# on conserve une localisation par commune, lorsqu'il y a plusieurs points de comptage
df_com <- oiseaux %>%
  group_by(codedep, codeinsee,commune) %>%
  summarise(longitude = mean(longitude),
            latitude = mean(latitude), .groups = "drop")

# On convertit les données de la commune en objet cartographique (objet sf)
c_com <- df_com %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)

# données du départementt
df_dep <- COGiter::departements %>%
  filter(REG == "44") %>%
  select(codedep = DEP, nomdep = NOM_DEP) %>%
  mutate(nomdep = as.character(nomdep))


l_dep <- c("99999", as.character(df_dep$codedep))
names(l_dep) <- c("Tous", df_dep$nomdep)

c_dep <- COGiter::departements_metro_geo %>%
  st_transform(4326) %>%
  filter(as.character(DEP) %in% df_dep$codedep) %>%
  mutate(codedep = as.character(DEP)) %>%
  select(-DEP)

df_especes <- oiseaux %>%
  summarise(nb = n(), .by = c(nomvern, cdnom)) %>%
  arrange(nomvern)

l_especes <- c(99999, df_especes$cdnom)
names(l_especes) <- c("Toutes espèces",
                      df_especes$nomvern)


# Le UI met en place la constitution de l'interface pour l'utilisateur : localisation des "inputs" et des éléments à afficher (les outputs)
#
# UI = interface utilisateur ----
ui <- fluidPage(


     h1("Promenade ornithologique en Grand Est",
        style = " background-color:Coral; padding:20px;"),
     h3("à l'occasion de vos prochaines vacances dans le Grand Est, où devrez vous aller pointer le bout de vos jumelles ?",
     style = " background-color:LightSalmon;padding:10px;"),
     br(),
     br(),
    sidebarLayout(
        sidebarPanel(
      h3("Choisissez l'espèce, et le département ici"),
      # selectInput : choix de l'espèce qui sera envoyé
      # vers la partie "server" qui traite les données.
      # l'identifiant s'appelle "choix_esp",
      # qui sera récupéré dans 'server'
      # en tant que input$choix_esp
          selectInput("choix_esp",
                    label = "Choix de l'espèce",
                    choices = l_especes
                    ),
      # selectInput : choix du département
          selectInput("choix_dep",
                      label = "Choix du département",
                      choices = l_dep
          ),
      # 3e selectInput
          sliderInput("nbcom",
                      "Nombre de communes à représenter :",
                      min = 1,
                      max = 10,
                      value = 3),
      br(),
      br(),
      #  fonctionne, et le PNG se trouve dans www.
      #  Inutile de le préciser :
      tags$img(src="zoiseaux.png", width="180px",style="display: block; margin-left: auto; margin-right: auto;"),
      # visualisation du dessin, méthode 2 :
          # imageOutput("image") ,
          h5("Merci à Augustin pour sa vision de l'ornithologue du Grand Est"),

        ),  #sidebarPanel
        # Show a plot of the generated distribution
        mainPanel(
          plotOutput("carte_obs"),
          # leafletOutput("carte_lf"), # provisoire
          br(), # ligne vide
          h3("Source des données"),
          h4("Ces données, collectées depuis avant 1900, sont le fruit du travail d’une grande diversité d’acteurs : associations naturalistes, services de l’État, bureaux d’études, fédérations, établissements de recherche, ainsi que des particuliers passionnés par la nature.

Elles ont été progressivement standardisées et intégrées dans les bases de données du Système d’Information de l’Inventaire du Patrimoine Naturel (SINP), accessibles à plusieurs échelles :
 "),
h4("  -  GINCO Grand Est (régionale)"),
h4("  -  OpenObs (nationale)"),
h4("  -  GBIF (internationale)"),
h4("Cette application a été réalisée pour le Concours de Visualisation de Données 2025 de Data Grand Est"),
br(),
h5("Le code source en R Shiny peut être téléchargé à la  page :"),
# lien vers page web :
a(href = "https://github.com/thierryzorn/cartoiseaux.git"
  ,target = "_blank"
  ,"Cliquer ici"),
br(),
h5("Auteur : Thierry ZORN, novembre 2025")
        ) # mainPanel
    ), # sidebarLayout
)  # ui

# Dans la partie "server", tous les calculs pour représenter les résultats qui seront affichés dans UI
# (cartes, graphiques, tableaux)
server <- function(input, output) {

  # les reactivevalues sont des variables internes qui
  # sont modifiées lorsqu'on modifie les "inputs"
  rv <- reactiveValues()
  rv$depchoisi <- NULL

  # affichage du dessin de l'oiseau (méthode lourde mais fonctionnelle)
  # output$image <- renderImage({
  #     list(src = "www/zoiseaux.png", height = "100%",
  #          align = "center")
  #   },
  #   deleteFile = FALSE
  # )


  # les "observeEvent" détectent les changements des "input"
  # et modifient les "reactivevalues" qui seront utilisées dans les "render".
  # Ici, rv$depchoisi et rv$c_comdep
  observeEvent(input$choix_dep, {
    message("obs_ev dep")
    if(input$choix_dep == "99999") {
      rv$depchoisi  <- "Grand Est"
      rv$c_comdep <- c_dep
    } else {
          tempo <- df_dep %>%
      filter(codedep == input$choix_dep) %>%
      pull(nomdep)
          message("tempo dep = ", tempo)
      rv$depchoisi <- tempo[[1]]
      rv$c_comdep <- c_dep %>%
        filter(codedep == input$choix_dep)
    } # else
  }) # observeEvent()

  # observeEvent qui génère rv$espchoisie.
  # Celui ci sera utilisé dans la carte
  observeEvent(input$choix_esp, {
    message("obs_ev esp")
    if(input$choix_esp == "99999") {
      rv$espchoisie  <- "Toutes espèces"
    } else {
      tempo <- df_especes %>%
        filter(cdnom == input$choix_esp) %>%
        pull(nomvern)
      message("tempo esp = ", tempo)
      rv$espchoisie <- tempo[[1]]
    }
  }) # observeEvent()



  # Le renderPlot utilise les reactive alues (rv)
  # et génère la carte (sous forme d'un ggplot,)
  # puis le transmet à l'UI via un output$carte_obs
  output$carte_obs <- renderPlot({
    if (rv$espchoisie == "Toutes espèces") {
      esp_chois_par_com <- oiseaux
    } else {
      esp_chois_par_com <- oiseaux %>%
        filter(nomvern == rv$espchoisie)
    }

    if (rv$depchoisi != "Grand Est") {
      esp_chois_par_com <- esp_chois_par_com %>%
        filter(departement == rv$depchoisi)
    }
    # observations à afficher dans la carte, en fonction des selectInput
    esp_chois_max_par_com <- esp_chois_par_com %>%
      group_by(codedep,codeinsee, commune) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(codedep,desc(n)) %>%
      group_by(codedep) %>%
      slice(seq(1,input$nbcom)) %>%
      # slice(1:3) %>%
      ungroup()

    # filtre selon le territoire avec right_join
    c_esp_par_com <- c_com %>%
      right_join(esp_chois_max_par_com %>%
                   select(codeinsee, n), by = "codeinsee")

    # carte ggplot ----
    g1 <- ggplot(rv$c_comdep) +
      # affichage des contours du territoire choisi
      geom_sf(fill="lightyellow",
              colour="purple") +
      # ajout des observations filtrées
      geom_sf(data = c_esp_par_com, aes(size = n)) +
      theme_void() +
      labs(title = if_else(input$nbcom == 1,
                           "La commune du département",
                           paste("Les", input$nbcom ,
                                 "communes de chaque département")
                           ),
           subtitle = paste("où l'on observe le plus de",
                            rv$espchoisie),
           # titre de la légende :
           size = "Nb d'obs")

    g1 +
      geom_label_repel(
        data = c_esp_par_com,
        # aes(label = typo_gare, geometry = geom),
        aes(label = commune, geometry = geometry),
        fill  =  "white",
        force = 50,
        # nudge_x = 1000,
        # nudge_y = 1000,
        label.padding = 0.2,
        stat = "sf_coordinates",
        color = "darkgreen",
        # color = "darkblue",
        size = 5
      )
  })

  # Essai (non abouti, mais fonctionnel),
  # de carte dynamique leaflet
  # rv$map <-  leaflet() %>% addTiles() %>%
  #   setView(-93.65, 42.0285, zoom = 17)

  # carte leaflet ----
  # output$carte_lf = renderLeaflet({
  #
  #   if (rv$espchoisie == "Toutes espèces") {
  #     esp_chois_par_com <- oiseaux
  #   } else {
  #     esp_chois_par_com <- oiseaux %>%
  #       filter(nomvern == rv$espchoisie)
  #   }
  #
  #   if (rv$depchoisi != "Grand Est") {
  #     esp_chois_par_com <- esp_chois_par_com %>%
  #       filter(departement == rv$depchoisi)
  #   }
  #   # lim_com <- seq(1,input$nbcom)
  #   esp_chois_max_par_com <- esp_chois_par_com %>%
  #     group_by(codedep,codeinsee, commune) %>%
  #     summarise(n = n(), .groups = "drop") %>%
  #     arrange(codedep,desc(n)) %>%
  #     group_by(codedep) %>%
  #     slice(seq(1,input$nbcom)) %>%
  #     # slice(1:3) %>%
  #     ungroup()
  #
  #   c_esp_par_com <- c_com %>%
  #     right_join(esp_chois_max_par_com %>%
  #                  select(codeinsee, n), by = "codeinsee")
  #
  #   leaflet() %>%
  #     addTiles() %>%
  #     addScaleBar()  %>%
  #     # Couche des departements en bleu
  #     addPolygons(data = rv$c_comdep,
  #                 color = "blue") %>%
  #     addCircleMarkers(data = c_esp_par_com,
  #                      fill = TRUE,
  #                      fillColor ="darkblue",
  #                      # fillColor =unname(couleurs_filtrees),
  #                      fillOpacity = 0.8,
  #                      color = "black",
  #                      weight = 1,
  #                      opacity = 0.8
  #                      ,radius = ~n/1000
  #                      ,label = ~commune
  #     )
  #   }) # renderLeaflet()
}

# Run the application
shinyApp(ui = ui, server = server)
