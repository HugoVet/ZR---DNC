# =============================================================================
#
#   OUTIL DE VISUALISATION CARTOGRAPHIQUE
#   Zones reglementees - Dermatose Nodulaire Contagieuse (DNC)
#
# =============================================================================
#
# DESCRIPTION :
#   Application web interactive (Shiny) permettant de visualiser l'evolution
#   temporelle des zones reglementees (ZP, ZS, ZV) instaurees lors de la
#   crise de DNC bovine. Un slider permet de naviguer dans le temps et
#   d'observer l'extension ou la reduction des zones au fil des arretes
#   prefectoraux.
#
# ZONES REGLEMENTEES (rappel reglementaire) :
#   - ZP (Zone de Protection) : perimetre de ~20 km autour du foyer confirme.
#     Restrictions maximales (mouvements interdits, visites veterinaires
#     obligatoires, biosecurite renforcee).
#   - ZS (Zone de Surveillance) : perimetre de ~50 km autour du foyer.
#     Restrictions intermediaires (mouvements sous derogation).
#   - ZV (Zone Vaccinale) : communes passant de ZS a un statut vaccinal
#     apres levee de la surveillance. Restrictions allegees.
#
# DONNEES D'ENTREE :
#   Fichier Excel (ZR_DNC.xlsx) contenant deux onglets :
#   - "ZP" : communes en zone de protection, avec pour chaque ligne :
#            Commune, Code INSEE, Code postal, Departement, Date de debut,
#            Commune du foyer, Date de fin, Raison de fin
#   - "ZS" : communes en zone de surveillance, avec en plus :
#            Raison d'entree ("Foyer" ou "ZP -> ZS")
#            Raison de fin ("ZS -> ZV", "ZS -> ZP", ou vide si en cours)
#   Les periodes ZV sont deduites automatiquement des sorties "ZS -> ZV".
#
# PREREQUIS :
#   Installer les packages R necessaires (une seule fois) :
#   install.packages(c("shiny", "leaflet", "sf", "readxl", "dplyr", "lubridate"))
#
# DONNEES GEOGRAPHIQUES :
#   Les contours communaux sont telecharges automatiquement depuis l'API
#   officielle geo.api.gouv.fr au premier lancement, puis sauvegardes
#   dans un fichier cache local (communes_geo_cache.rds).
#   -> Supprimer ce fichier pour forcer un re-telechargement
#      (necessaire si de nouveaux departements apparaissent dans l'Excel).
#
# UTILISATION :
#   1. Placer ce script et le fichier Excel dans le meme dossier
#   2. Ouvrir ce script dans RStudio
#   3. Lancer avec : shiny::runApp("app_zones_dnc.R")
#   4. Utiliser le slider pour naviguer dans le temps
#   5. Cliquer sur une commune pour voir ses details
#   6. Appuyer sur le bouton Play pour animer la progression
#
# AUTEUR : BLIN Hugo - Etudiant vétérinaire et IESPV - EPIA INRAE
# DATE :   Mars 2026
#
# =============================================================================


# --- Chargement des packages -------------------------------------------------

library(shiny)      # Framework d'application web interactive
library(leaflet)    # Cartes interactives (fond de carte + polygones)
library(sf)         # Manipulation de donnees geographiques (shapefiles, GeoJSON)
library(readxl)     # Lecture de fichiers Excel (.xlsx)
library(dplyr)      # Manipulation de tableaux de donnees (filtres, jointures)
library(lubridate)  # Manipulation de dates


# =============================================================================
# 1. CONFIGURATION
# =============================================================================
# Modifier ces chemins si les fichiers sont places ailleurs.

EXCEL_PATH <- "ZR_DNC.xlsx"            # Fichier Excel des zones reglementees
CACHE_FILE <- "communes_geo_cache.rds" # Cache local des contours communaux


# =============================================================================
# 2. LECTURE ET PREPARATION DES DONNEES EXCEL
# =============================================================================
# On lit les onglets ZP et ZS, puis on construit un historique complet
# de toutes les periodes ou chaque commune se trouvait dans une zone donnee.
# Le code INSEE est formate sur 5 chiffres avec sprintf() car Excel stocke
# les codes du departement 01 (Ain) sans le zero initial (ex: 1053 au lieu
# de 01053), ce qui empecherait la correspondance avec les geometries.

cat("Lecture du fichier Excel...\n")

# --- Onglet ZP (Zone de Protection) ---
zp_raw <- read_excel(EXCEL_PATH, sheet = "ZP") |>
  mutate(
    code_insee = sprintf("%05d", as.integer(`Code INSEE`)),
    date_debut = as_date(`Date de début`),
    date_fin   = as_date(`Date de fin`),
    raison_fin = `Raison de fin`
  ) |>
  select(commune = Commune, code_insee, departement = Departement,
         date_debut, date_fin, raison_fin)

# --- Onglet ZS (Zone de Surveillance) ---
# La colonne "Raison" indique pourquoi la commune entre en ZS :
#   "Foyer"    = entree directe lors de la declaration d'un nouveau foyer
#   "ZP -> ZS" = la ZP est levee, la commune passe en ZS
zs_raw <- read_excel(EXCEL_PATH, sheet = "ZS") |>
  mutate(
    code_insee = sprintf("%05d", as.integer(`Code INSEE`)),
    date_debut = as_date(`Date de début`),
    date_fin   = as_date(`Date de fin`),
    raison_fin = `Raison de fin`,
    raison     = Raison
  ) |>
  select(commune = Commune, code_insee, departement = Departement,
         date_debut, date_fin, raison, raison_fin)


# =============================================================================
# 3. CONSTRUCTION DE L'HISTORIQUE DES PERIODES
# =============================================================================
# On cree un tableau unique "periodes" ou chaque ligne represente un
# intervalle [date_debut, date_fin[ pendant lequel une commune est dans
# une zone donnee. C'est la source unique pour reconstituer l'etat des
# zones a n'importe quelle date.
#
# Cycle de vie typique d'une commune lors d'un foyer :
#   1. Foyer declare   -> commune entre en ZP (date arrete)
#   2. ZP levee        -> commune passe en ZS (ZP -> ZS)
#   3. ZS levee        -> commune passe en ZV (ZS -> ZV)
#   4. ZV              -> reste active indefiniment (pas de date de fin)

# --- Periodes ZP ---
periodes_zp <- zp_raw |>
  transmute(code_insee, commune, departement,
            date_debut, date_fin, zone = "ZP")

# --- Periodes ZS ---
periodes_zs <- zs_raw |>
  transmute(code_insee, commune, departement,
            date_debut, date_fin, zone = "ZS")

# --- Periodes ZV (deduites automatiquement) ---
# Les ZV n'ont pas d'onglet dedie dans l'Excel. Elles sont deduites des
# communes dont la colonne "Raison de fin" en ZS vaut "ZS -> ZV".
# La date de debut de la ZV = date de fin de la ZS.
# date_fin = NA signifie "toujours active" (la ZV n'a pas de date de levee).
periodes_zv <- zs_raw |>
  filter(raison_fin == "ZS -> ZV") |>
  transmute(code_insee, commune, departement,
            date_debut = date_fin,
            date_fin   = as_date(NA),
            zone = "ZV")

# --- Assemblage de toutes les periodes ---
periodes <- bind_rows(periodes_zp, periodes_zs, periodes_zv) |>
  arrange(code_insee, date_debut)


# =============================================================================
# 4. IDENTIFICATION DES DATES-CLES
# =============================================================================
# Les "dates-cles" sont les dates ou au moins une commune change de statut
# (entree ou sortie d'une zone). Entre deux dates-cles consecutives,
# l'etat de la carte est identique.
# Le slider couvre toutes les dates jour par jour, mais la carte ne se
# redessine que lorsqu'on franchit une date-cle -> performance optimale.

dates_cles <- sort(unique(c(periodes$date_debut, periodes$date_fin)))
dates_cles <- dates_cles[!is.na(dates_cles)]

cat(length(dates_cles), "dates-cles identifiees\n")
cat("Periode :", as.character(min(dates_cles)), "->",
    as.character(max(dates_cles)), "\n")
cat("Exemples codes INSEE :", head(unique(periodes$code_insee), 10), "\n")


# =============================================================================
# 5. FONCTION DE CALCUL DU STATUT A UNE DATE
# =============================================================================
# Pour une date donnee, renvoie la liste des communes actives et leur zone.
# Si une commune apparait dans plusieurs zones simultanement (ce qui peut
# arriver lors des transitions entre arretes), on garde la zone la plus
# restrictive selon la hierarchie reglementaire : ZP > ZS > ZV.

statut_a_date <- function(d, periodes) {
  actives <- periodes |>
    filter(date_debut <= d & (is.na(date_fin) | date_fin > d))

  actives |>
    mutate(priorite = case_when(
      zone == "ZP" ~ 1,   # Priorite maximale (plus restrictif)
      zone == "ZS" ~ 2,
      zone == "ZV" ~ 3,
      TRUE ~ 99
    )) |>
    group_by(code_insee) |>
    slice_min(priorite, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(code_insee, commune, departement, zone)
}


# =============================================================================
# 6. CHARGEMENT DES GEOMETRIES COMMUNALES (contours des communes)
# =============================================================================
# Les contours sont necessaires pour afficher les polygones colores sur la
# carte. Ils proviennent de l'API officielle geo.api.gouv.fr.
#
# Au premier lancement, le script :
#   1. Identifie les departements presents dans les donnees
#   2. Telecharge les contours de toutes les communes de ces departements
#   3. Telecharge aussi les communes deleguees/associees (anciennes communes
#      ayant fusionne en "communes nouvelles" mais dont l'ancien code INSEE
#      est encore utilise dans les arretes prefectoraux)
#   4. Simplifie les geometries (st_simplify) pour alleger l'affichage
#   5. Sauvegarde le tout dans un fichier cache (.rds)
#
# Aux lancements suivants, le cache est directement charge (~1 seconde).
#
# /!\ Si vous ajoutez des communes de NOUVEAUX departements dans l'Excel,
#     supprimez le fichier communes_geo_cache.rds pour forcer le
#     re-telechargement.

if (file.exists(CACHE_FILE)) {
  cat("Chargement du cache geometrique...\n")
  communes_geo <- readRDS(CACHE_FILE)
} else {
  cat("Telechargement des contours depuis geo.api.gouv.fr...\n")

  codes_concernes <- unique(periodes$code_insee)
  deps <- unique(substr(codes_concernes, 1, 2))
  cat("Departements a telecharger :", paste(deps, collapse = ", "), "\n")

  geo_list <- list()
  for (dep in deps) {
    cat("  -> Departement", dep, "... ")

    # Communes actuelles (COG en vigueur)
    url_com <- paste0(
      "https://geo.api.gouv.fr/departements/", dep,
      "/communes?format=geojson&geometry=contour"
    )
    tryCatch({
      g <- st_read(url_com, quiet = TRUE) |> select(code_insee = code, geometry)
      geo_list[[paste0("com_", dep)]] <- g
      cat(nrow(g), "communes")
    }, error = function(...) cat("ERREUR communes"))

    # Communes deleguees (anciennes communes ayant fusionne)
    url_del <- paste0(
      "https://geo.api.gouv.fr/communes_associees_deleguees",
      "?codeDepartement=", dep,
      "&format=geojson&geometry=contour"
    )
    tryCatch({
      g <- st_read(url_del, quiet = TRUE) |> select(code_insee = code, geometry)
      geo_list[[paste0("del_", dep)]] <- g
      cat(" +", nrow(g), "deleguees")
    }, error = function(...) cat(" (pas de deleguees)"))

    cat("\n")
  }

  communes_geo <- bind_rows(geo_list)

  # En cas de doublon (code present en commune actuelle ET deleguee),
  # on garde la commune actuelle (listee en premier)
  communes_geo <- communes_geo[!duplicated(communes_geo$code_insee), ]

  # Simplification des contours : reduit le nombre de points des polygones
  # pour alleger le poids en memoire et accelerer le rendu navigateur.
  # dTolerance = 0.001 degre ~ 100 metres. Impact visuel negligeable.
  communes_geo <- st_simplify(communes_geo, dTolerance = 0.001,
                              preserveTopology = TRUE)

  cat("Total :", nrow(communes_geo), "geometries chargees et simplifiees\n")

  saveRDS(communes_geo, CACHE_FILE)
  cat("Cache sauvegarde dans", CACHE_FILE, "\n")
}

# --- Diagnostic : communes presentes dans l'Excel mais sans geometrie ---
# (peut arriver si un code INSEE est errone ou si la commune n'existe plus)
codes_concernes <- unique(periodes$code_insee)
manquantes <- setdiff(codes_concernes, communes_geo$code_insee)
cat(length(codes_concernes) - length(manquantes), "/",
    length(codes_concernes), "communes trouvees\n")
if (length(manquantes) > 0) {
  cat("Communes introuvables :", paste(manquantes, collapse = ", "), "\n")
}


# =============================================================================
# 7. PRE-CALCUL DES SNAPSHOTS
# =============================================================================
# Pour chaque date-cle, on calcule a l'avance l'etat complet de la carte :
# quelles communes sont dans quelle zone, avec leur geometrie associee.
# Le resultat est stocke dans une liste indexee par date.
# Quand l'utilisateur deplace le slider, on pioche directement dans cette
# liste -> affichage instantane, pas de recalcul.

cat("Pre-calcul des", length(dates_cles), "snapshots...\n")

snapshots <- list()
for (d in dates_cles) {
  d_date <- as_date(d)
  statuts <- statut_a_date(d_date, periodes)
  # inner_join : ne garde que les communes ayant un statut ET une geometrie
  snap <- communes_geo |>
    inner_join(statuts, by = "code_insee")
  snapshots[[as.character(d_date)]] <- snap
}

cat("Snapshots pre-calcules.\n")


# =============================================================================
# 8. COULEURS DES ZONES
# =============================================================================

couleurs_zones <- c(
  "ZP" = "#D32F2F",  # Rouge  - Zone de protection
  "ZS" = "#4CAF50",  # Vert   - Zone de surveillance
  "ZV" = "#1976D2"   # Bleu   - Zone vaccinale
)

# Palette Leaflet : assure un mapping couleur fiable dans addPolygons()
pal_zones <- colorFactor(
  palette = unname(couleurs_zones),
  levels  = names(couleurs_zones)
)


# =============================================================================
# 9. INTERFACE UTILISATEUR (UI)
# =============================================================================
# L'interface comporte :
# - Un panneau lateral avec le slider temporel, les compteurs par zone,
#   et la legende des couleurs
# - Une carte Leaflet en zone principale

ui <- fluidPage(

  # --- Style CSS (theme sombre) ---
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$style(HTML("
      body { background-color: #1a1a2e; color: #e0e0e0;
             font-family: 'Segoe UI', sans-serif; }
      .well { background-color: #16213e; border: 1px solid #0f3460; }
      h2 { color: #e94560; font-weight: 700; margin-bottom: 5px; }
      h4 { color: #aaa; font-weight: 400; margin-top: 0; }
      .info-box { background: #16213e; border-radius: 8px; padding: 12px 16px;
                  margin: 4px 0; text-align: center; border: 1px solid #0f3460; }
      .info-box .count { font-size: 28px; font-weight: 700; }
      .info-box .label { font-size: 12px; color: #aaa;
                         text-transform: uppercase; }
      .irs--shiny .irs-bar { background: #e94560;
                             border-top: 1px solid #e94560;
                             border-bottom: 1px solid #e94560; }
      .irs--shiny .irs-single { background: #e94560; }
      .leaflet-container { border-radius: 8px; }
    "))
  ),

  # --- Titre ---
  titlePanel(
    div(
      h2("Zones reglementees - Crise DNC"),
      h4("Evolution temporelle des ZP, ZS et ZV par commune")
    )
  ),

  sidebarLayout(

    # --- Panneau lateral ---
    sidebarPanel(
      width = 3,

      # Slider de dates : couvre toute la periode jour par jour.
      # Le bouton Play avance automatiquement (intervalle = 200 ms/jour).
      sliderInput(
        "date_sel",
        label = "Date",
        min   = min(dates_cles),
        max   = max(dates_cles),
        value = min(dates_cles),
        step  = 1,
        animate = animationOptions(interval = 200, loop = FALSE),
        timeFormat = "%d/%m/%Y"
      ),
      hr(),

      # Compteurs dynamiques par zone
      uiOutput("stats_zp"),
      uiOutput("stats_zs"),
      uiOutput("stats_zv"),
      uiOutput("stats_total"),
      hr(),

      # Legende des couleurs
      div(
        style = "font-size: 12px; color: #888;",
        p(HTML(paste0("<span style='color:#D32F2F;'>&#9632;</span>",
                      " ZP - Zone de protection"))),
        p(HTML(paste0("<span style='color:#4CAF50;'>&#9632;</span>",
                      " ZS - Zone de surveillance"))),
        p(HTML(paste0("<span style='color:#1976D2;'>&#9632;</span>",
                      " ZV - Zone vaccinale")))
      )
    ),

    # --- Carte ---
    mainPanel(
      width = 9,
      leafletOutput("carte", height = "85vh")
    )
  )
)


# =============================================================================
# 10. LOGIQUE SERVEUR
# =============================================================================

server <- function(input, output, session) { # session requis par Shiny

  # --- Determiner la date-cle active ---
  # Le slider avance jour par jour, mais les zones ne changent qu'aux
  # dates-cles. Pour une date quelconque, on cherche la derniere date-cle
  # anterieure ou egale.
  # Exemple : slider au 5 juillet -> date-cle = 29 juin
  #           (rien n'a change entre les deux)
  date_cle_courante <- reactive({
    d <- input$date_sel
    idx <- max(which(dates_cles <= d))
    dates_cles[idx]
  })

  # --- Recuperer le snapshot pre-calcule pour cette date-cle ---
  donnees_date <- reactive({
    snapshots[[as.character(date_cle_courante())]]
  })

  # --- Compteurs de communes par zone (panneau lateral) ---
  output$stats_zp <- renderUI({
    df <- donnees_date()
    if (is.null(df)) return()
    n <- sum(df$zone == "ZP")
    div(class = "info-box",
        div(class = "count", style = "color: #D32F2F;", n),
        div(class = "label", "Communes en ZP"))
  })
  output$stats_zs <- renderUI({
    df <- donnees_date()
    if (is.null(df)) return()
    n <- sum(df$zone == "ZS")
    div(class = "info-box",
        div(class = "count", style = "color: #4CAF50;", n),
        div(class = "label", "Communes en ZS"))
  })
  output$stats_zv <- renderUI({
    df <- donnees_date()
    if (is.null(df)) return()
    n <- sum(df$zone == "ZV")
    div(class = "info-box",
        div(class = "count", style = "color: #1976D2;", n),
        div(class = "label", "Communes en ZV"))
  })
  output$stats_total <- renderUI({
    df <- donnees_date()
    if (is.null(df)) return()
    n <- nrow(df)
    div(class = "info-box",
        div(class = "count", style = "color: #e0e0e0;", n),
        div(class = "label", "Total communes"))
  })

  # --- Carte de base (rendue une seule fois) ---
  # Le fond de carte (tuiles) et la legende sont fixes.
  # Seuls les polygones des communes sont mis a jour dynamiquement.
  output$carte <- renderLeaflet({
    leaflet() |>
      addProviderTiles(providers$CartoDB.DarkMatter) |>
      setView(lng = 5.8, lat = 45.9, zoom = 8) |>
      addLegend(
        position = "bottomright",
        colors   = unname(couleurs_zones),
        labels   = names(couleurs_zones),
        title    = "Zone",
        opacity  = 0.8
      )
  })

  # --- Mise a jour dynamique des polygones ---
  #
  # OPTIMISATION 1 - Skip si rien n'a change :
  #   Le slider avance jour par jour mais la carte ne change qu'aux dates-cles.
  #   On memorise la derniere date-cle affichee (prev_date_cle) et on ne
  #   redessine que si elle a change.
  #
  # OPTIMISATION 2 - Alternance de groupes (anti-flash) :
  #   Au lieu de vider la carte puis dessiner (= ecran noir fugitif),
  #   on utilise deux groupes alternes "A" et "B". On dessine le nouveau
  #   dans le groupe inactif, PUIS on efface l'ancien. La carte n'est
  #   jamais vide entre deux etats.

  prev_date_cle <- reactiveVal(NULL)  # Derniere date-cle dessinee
  groupe_actif  <- reactiveVal("A")   # Groupe Leaflet visible ("A" ou "B")

  observe({
    dc <- as.character(date_cle_courante())
    prev <- isolate(prev_date_cle())

    # Rien a faire si la date-cle n'a pas change
    if (!is.null(prev) && identical(dc, prev)) return()
    prev_date_cle(dc)

    df <- snapshots[[dc]]
    proxy <- leafletProxy("carte")

    ancien  <- isolate(groupe_actif())
    nouveau <- ifelse(ancien == "A", "B", "A")

    # 1) Dessiner les polygones dans le nouveau groupe
    if (!is.null(df) && nrow(df) > 0) {
      proxy |>
        addPolygons(
          data        = df,
          group       = nouveau,
          fillColor   = ~pal_zones(zone),
          fillOpacity = 0.55,
          color       = ~pal_zones(zone),
          weight      = 1,
          opacity     = 0.8,
          # Label au survol (nom + zone, sans cliquer)
          label       = ~paste0(commune, " (", zone, ")"),
          # Popup au clic (details complets)
          popup       = ~paste0(
            "<strong>", commune, "</strong><br>",
            "Code INSEE : ", code_insee, "<br>",
            "Departement : ", departement, "<br>",
            "Zone : <span style='color:", couleurs_zones[zone],
            ";font-weight:700'>", zone, "</span>"
          ),
          highlightOptions = highlightOptions(
            weight = 3, color = "#FFF", fillOpacity = 0.75,
            bringToFront = TRUE
          )
        )
    }

    # 2) Effacer l'ancien groupe (le nouveau est deja visible)
    proxy |> clearGroup(ancien)
    groupe_actif(nouveau)
  })
}


# =============================================================================
# LANCEMENT DE L'APPLICATION
# =============================================================================

shinyApp(ui, server)