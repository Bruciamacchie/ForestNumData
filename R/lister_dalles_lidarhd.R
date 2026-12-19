#' Liste des dalles LidarHD Concernées par une zone d'intérêt
#'
#' @description La fonction peut être utilisée dans un dplyr::mutate.
#'
#' @param zone périmètre de la zone d'intérêt au format sf
#' @param buffer par défaut le buffer autour de la zone d'intérêt est égal à 50m.
#' @param page seuil du nombre de page mis par l'IGN. Par défaut page est égal à 1000.
#'
#' @author Max Bruciamacchie (with CLAUDE !)
#' @export


lister_dalles_lidarhd <- function(zone, buffer = 50, page = 1000) {

  WFS_URL   <- "https://data.geopf.fr/wfs/ows"
  WFS_LAYER <- "IGNF_LIDAR-HD_METADONNEE:metadata"

  stopifnot(inherits(zone, c("sf", "sfc")))
  if (is.na(st_crs(zone))) stop("L'objet sf n'a pas de SCR défini.")

  # Travail en Lambert-93 (dalles kilométriques en 2154)
  zone_l93 <- st_union(st_transform(st_geometry(zone), 2154))
  if (buffer > 0) zone_l93 <- st_buffer(zone_l93, buffer)

  bb <- st_bbox(zone_l93)
  bbox_txt <- paste(c(bb["xmin"], bb["ymin"], bb["xmax"], bb["ymax"]),
                    collapse = ",")

  # Requêtes paginées (le service plafonne le nombre d'objets par réponse)
  res   <- list()
  start <- 0
  repeat {
    req <- request(WFS_URL) |>
      req_url_query(
        SERVICE      = "WFS",
        VERSION      = "2.0.0",
        REQUEST      = "GetFeature",
        TYPENAMES    = WFS_LAYER,
        OUTPUTFORMAT = "application/json",
        SRSNAME      = "EPSG:2154",
        BBOX         = paste0(bbox_txt, ",EPSG:2154"),
        COUNT        = page,
        STARTINDEX   = start
      ) |>
      req_retry(max_tries = 3) |>
      req_timeout(120)

    txt <- resp_body_string(req_perform(req))
    lot <- st_read(txt, quiet = TRUE)
    if (nrow(lot) == 0) break
    res[[length(res) + 1]] <- lot
    if (nrow(lot) < page) break
    start <- start + page
  }

  if (length(res) == 0) {
    message("Aucune dalle LiDAR HD publiée sur cette zone.")
    return(invisible(NULL))
  }

  dalles <- do.call(rbind, res)
  if (is.na(st_crs(dalles))) st_crs(dalles) <- 2154
  dalles <- st_transform(dalles, 2154)

  # Ne garder que les dalles qui touchent réellement la géométrie
  # (la BBOX en renvoie davantage pour une forme non rectangulaire)
  dalles <- dalles[lengths(st_intersects(dalles, zone_l93)) > 0, ]

  # Champ contenant l'URL du nuage de points
  champ_url <- intersect(c("url_npl", "url"), names(dalles))[1]
  if (is.na(champ_url)) {
    stop("Champ d'URL introuvable. Champs disponibles : ",
         paste(names(dalles), collapse = ", "))
  }
  dalles$url_laz <- trimws(dalles[[champ_url]])
  dalles <- dalles[!is.na(dalles$url_laz) & dalles$url_laz != "", ]
  dalles <- dalles[!duplicated(dalles$url_laz), ]

  # Nom de fichier tiré de l'URL (sans paramètres éventuels)
  dalles$fichier <- basename(sub("\\?.*$", "", dalles$url_laz))

  message(nrow(dalles), " dalle(s) trouvée(s).")
  dalles
}
