 =============================================================================

   OUTIL DE VISUALISATION CARTOGRAPHIQUE
   Zones reglementees - Dermatose Nodulaire Contagieuse (DNC)

 =============================================================================

 DESCRIPTION :
   Application web interactive (Shiny) permettant de visualiser l'evolution
   temporelle des zones reglementees (ZP, ZS, ZV) instaurees lors de la
   crise de DNC bovine. Un slider permet de naviguer dans le temps et
   d'observer l'extension ou la reduction des zones au fil des arretes
   prefectoraux.

 ZONES REGLEMENTEES (rappel reglementaire) :
   - ZP (Zone de Protection) : perimetre de ~20 km autour du foyer confirme.
     Restrictions maximales (mouvements interdits, visites veterinaires
     obligatoires, biosecurite renforcee).
   - ZS (Zone de Surveillance) : perimetre de ~50 km autour du foyer.
     Restrictions intermediaires (mouvements sous derogation).
   - ZV (Zone Vaccinale) : communes passant de ZS a un statut vaccinal
     apres levee de la surveillance. Restrictions allegees.

 DONNEES D'ENTREE :
   Fichier Excel (ZR_DNC.xlsx) contenant deux onglets :
   - "ZP" : communes en zone de protection, avec pour chaque ligne :
            Commune, Code INSEE, Code postal, Departement, Date de debut,
            Commune du foyer, Date de fin, Raison de fin
   - "ZS" : communes en zone de surveillance, avec en plus :
            Raison d'entree ("Foyer" ou "ZP -> ZS")
            Raison de fin ("ZS -> ZV", "ZS -> ZP", ou vide si en cours)
   Les periodes ZV sont deduites automatiquement des sorties "ZS -> ZV".

 PREREQUIS :
   Installer les packages R necessaires (une seule fois) :
   install.packages(c("shiny", "leaflet", "sf", "readxl", "dplyr", "lubridate"))

 DONNEES GEOGRAPHIQUES :
   Les contours communaux sont telecharges automatiquement depuis l'API
   officielle geo.api.gouv.fr au premier lancement, puis sauvegardes
   dans un fichier cache local (communes_geo_cache.rds).
   -> Supprimer ce fichier pour forcer un re-telechargement
      (necessaire si de nouveaux departements apparaissent dans l'Excel).

 UTILISATION :
   1. Placer ce script et le fichier Excel dans le meme dossier
   2. Ouvrir ce script dans RStudio
   3. Lancer avec : shiny::runApp("app_zones_dnc.R")
   4. Utiliser le slider pour naviguer dans le temps
   5. Cliquer sur une commune pour voir ses details
   6. Appuyer sur le bouton Play pour animer la progression
