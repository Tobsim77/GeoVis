# GeoVis: einmalige lokale Datenvorbereitung.
# Starte im GeoVis-Projektverzeichnis: source("prepare_geovis.R")
# Die Shiny-App benoetigt danach kein terra und kein mgcv.

options(timeout = max(300L, getOption("timeout")))

prepare_packages <- c(
  "shiny", "dplyr", "tidyr", "readr", "bslib", "lubridate",
  "jsonlite", "ggplot2", "plotly", "scales", "terra", "mgcv"
)
missing_packages <- prepare_packages[!vapply(prepare_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  message("Installiere fehlende Pakete: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages)
}

library(dplyr)
library(tidyr)
library(lubridate)
library(jsonlite)
library(terra)
library(mgcv)

geovis_api <- "https://dataset.api.hub.geosphere.at/v1"

# GeoSphere API: max. 240 Anfragen/Stunde, daher mindestens 17 s zwischen Downloads.
# Bei HTTP 429 nicht sofort erneut versuchen, sondern das Stundenlimit abwarten.
# Auf Windows wird curl.exe weiterhin als Alternative bei lokalen TLS-Fehlern genutzt.
geovis_download <- local({
  last_request <- as.POSIXct("1970-01-01", tz = "UTC")
  
  function(url, dest, attempts = 4L) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    
    for (attempt in seq_len(attempts)) {
      elapsed <- as.numeric(difftime(Sys.time(), last_request, units = "secs"))
      if (is.finite(elapsed) && elapsed < 17) {
        Sys.sleep(17 - elapsed)
      }
      last_request <<- Sys.time()
      
      if (file.exists(dest)) unlink(dest)
      err <- tryCatch({
        status <- suppressWarnings(utils::download.file(
          url, destfile = dest, method = "libcurl", mode = "wb", quiet = TRUE
        ))
        if (!identical(as.integer(status), 0L)) stop("Download-Status: ", status)
        if (!file.exists(dest) || file.info(dest)$size == 0L) stop("Leere Antwort")
        NULL
      }, error = function(e) conditionMessage(e))
      if (is.null(err)) return(invisible(dest))
      
      if (.Platform$OS.type == "windows") {
        curl_bin <- Sys.which("curl.exe")
        if (nzchar(curl_bin)) {
          curl_out <- suppressWarnings(tryCatch(
            system2(curl_bin, args = c(
              "--fail", "--location", "--silent", "--show-error",
              "--connect-timeout", "30", "--max-time", "300",
              "--output", shQuote(normalizePath(dest, winslash = "/", mustWork = FALSE)),
              shQuote(url)
            ), stdout = TRUE, stderr = TRUE),
            error = function(e) structure(conditionMessage(e), status = 1L)
          ))
          curl_status <- attr(curl_out, "status")
          if (is.null(curl_status)) curl_status <- 0L
          if (curl_status == 0L && file.exists(dest) && file.info(dest)$size > 0) {
            return(invisible(dest))
          }
          err <- paste(err, paste(curl_out, collapse = " "))
        }
      }
      
      if (file.exists(dest)) unlink(dest)
      message("Downloadversuch ", attempt, "/", attempts, " fehlgeschlagen: ", err)
      
      if (attempt < attempts && grepl("429", err, fixed = TRUE)) {
        message("HTTP 429: GeoSphere-Stundenlimit erreicht. Pausiere 65 Minuten; ",
                "der Checkpoint bleibt unveraendert.")
        Sys.sleep(65 * 60)
      } else if (attempt < attempts) {
        Sys.sleep(min(60, 2^attempt * 5))
      }
    }
    
    stop("GeoSphere-Download fehlgeschlagen: ", url,
         "\nBereits gespeicherte Checkpoints bleiben erhalten.")
  }
})

geovis_metadata <- function(filename, url, expected_frequency = NULL) {
  if (file.exists(filename)) {
    parsed <- tryCatch(jsonlite::fromJSON(filename), error = function(e) NULL)
    if (!is.null(parsed) &&
        (is.null(expected_frequency) || identical(parsed$frequency, expected_frequency))) {
      return(parsed)
    }
    warning("Metadatendatei ist ungueltig oder hat eine falsche Zeitaufloesung; lade neu: ", filename)
  }
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  geovis_download(url, tmp)
  parsed <- jsonlite::fromJSON(tmp)
  if (!is.list(parsed) || is.null(parsed$parameters)) {
    stop("GeoSphere-Metadaten haben ein unerwartetes Format: ", url)
  }
  if (!is.null(expected_frequency) && !identical(parsed$frequency, expected_frequency)) {
    stop("GeoSphere hat eine unerwartete Zeitaufloesung geliefert: ", parsed$frequency)
  }
  if (!file.copy(tmp, filename, overwrite = TRUE)) stop("Kann ", filename, " nicht speichern")
  parsed
}

# Auch die Stations-Metadaten werden lokal gespeichert, damit app.R
# beim Start keinen Metadaten-Request ausfuehren muss.
prepare_station_metadata <- function() {
  resources <- c(
    metadata_10min = "klima-v2-10min",
    metadata_hourly = "klima-v2-1h",
    metadata_daily = "klima-v2-1d",
    metadata_monthly = "klima-v2-1m"
  )
  for (name in names(resources)) {
    geovis_metadata(
      paste0(name, ".json"),
      paste0(geovis_api, "/station/historical/", resources[[name]], "/metadata")
    )
  }
}

# Wenn df_elevation.rds fehlt, lassen sich die Hoehen aus dem DEM
# passend zum SPARTACUS-Raster (EPSG:3416) berechnen.
prepare_elevation <- function(slopes_path = "slopes.rds", elevation_path = "df_elevation.rds") {
  if (file.exists(elevation_path)) return(invisible(elevation_path))
  
  candidates <- c("elevation/AUT_elv_msk.tif", "INCA_v2_DEM.nc")
  source_dem <- candidates[file.exists(candidates)]
  if (!length(source_dem)) {
    stop("Weder df_elevation.rds noch ein DEM gefunden. ",
         "Bitte elevation/AUT_elv_msk.tif oder INCA_v2_DEM.nc in den Projektordner legen.")
  }
  if (!file.exists(slopes_path)) stop("Zuerst slopes.rds erzeugen.")
  message("Erzeuge df_elevation.rds aus ", source_dem[[1]], " ...")
  sl <- readRDS(slopes_path)
  if (!all(c("X", "Y") %in% names(sl))) stop("slopes.rds enthaelt keine X/Y-Koordinaten")
  
  xx <- sort(unique(sl$X))
  yy <- sort(unique(sl$Y))
  dx <- if (length(xx) >= 2L) median(diff(xx)) else 1000
  dy <- if (length(yy) >= 2L) median(diff(yy)) else 1000
  template <- terra::rast(
    nrows = length(yy), ncols = length(xx),
    xmin = min(xx) - dx / 2, xmax = max(xx) + dx / 2,
    ymin = min(yy) - dy / 2, ymax = max(yy) + dy / 2,
    crs = "EPSG:3416"
  )
  dem <- terra::rast(source_dem[[1]])
  if (terra::nlyr(dem) > 1L) dem <- dem[[1]]
  aligned <- terra::project(dem, template, method = "bilinear")
  v <- terra::extract(aligned, as.matrix(sl[, c("X", "Y")]))
  altitude <- v[[ncol(v)]]
  elevation <- tibble(X = sl$X, Y = sl$Y, altitude = altitude) |>
    filter(is.finite(altitude))
  if (nrow(elevation) < 100L) {
    stop("DEM und SPARTACUS-Raster ueberlappen zu wenig. Bitte CRS/Koordinaten kontrollieren.")
  }
  saveRDS(elevation, elevation_path, compress = "xz")
  invisible(elevation_path)
}

create_slopes <- function(path = "slopes.rds") {
  if (file.exists(path)) {
    message("Bestehende slopes.rds wird verwendet (keine erneuten Rasterdownloads).")
    return(invisible(path))
  }
  
  resource_id <- "spartacus-v3-1m-1km"
  metadata <- geovis_metadata(
    "metadata_km.json",
    paste0(geovis_api, "/grid/historical/", resource_id, "/metadata"),
    expected_frequency = "1MS"
  )
  bbox <- paste(metadata$bbox_outer, collapse = ",")
  first <- as.Date(substr(metadata$start_time, 1, 10))
  last <- min(
    as.Date(substr(metadata$end_time, 1, 10)),
    as.Date(sprintf("%04d-12-01", lubridate::year(Sys.Date()) - 1L))
  )
  if (is.na(first) || is.na(last) || last < first) stop("Keine abgeschlossenen Jahre verfuegbar")
  dates <- seq.Date(first, last, by = "month")
  endpoint <- paste0(geovis_api, "/grid/historical/", resource_id)
  
  checkpoint_path <- file.path("data", "slopes_checkpoint.rds")
  dir.create("data", showWarnings = FALSE, recursive = TRUE)
  if (file.exists(checkpoint_path)) {
    state <- readRDS(checkpoint_path)
    if (!identical(state$resource_id, resource_id) ||
        !identical(state$parameter, "TM24") ||
        !identical(state$dates, as.character(dates))) {
      stop("Zwischenstand stammt aus einer anderen Datenquelle oder einem anderen Zeitraum. ",
           "Bitte data/slopes_checkpoint.rds sichern und aus dem Projektordner entfernen, ",
           "danach die Vorbereitung erneut starten.")
    }
    message("Setze Monatsverarbeitung nach Monat ", state$last_i, " fort.")
  } else {
    state <- list(resource_id = resource_id, parameter = "TM24",
                  dates = as.character(dates), last_i = 0L,
                  grid = NULL, n = NULL, sum_t = NULL, sum_y = NULL,
                  sum_t2 = NULL, sum_ty = NULL)
  }
  
  if (state$last_i < length(dates)) {
    for (i in seq.int(state$last_i + 1L, length(dates))) {
      t <- as.numeric(dates[i] - dates[1]) / 365.2425
      dt <- format(dates[i], "%Y-%m-%dT00:00")
      url <- paste0(endpoint,
                    "?parameters=TM24&start=", dt,
                    "&end=", dt,
                    "&bbox=", bbox,
                    "&output_format=netcdf")
      tmp <- tempfile(fileext = ".nc")
      raster_values <- tryCatch({
        geovis_download(url, tmp)
        r <- terra::rast(tmp)
        if (terra::nlyr(r) > 1L) r <- r[[1]]
        val <- as.numeric(terra::values(r, mat = FALSE))
        if (is.null(state$grid)) {
          xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
          state$grid <- tibble(X = xy[, 1], Y = xy[, 2])
          k <- nrow(state$grid)
          state$n <- integer(k)
          state$sum_t <- numeric(k)
          state$sum_y <- numeric(k)
          state$sum_t2 <- numeric(k)
          state$sum_ty <- numeric(k)
        }
        if (length(val) != nrow(state$grid)) stop("Rastergroesse veraendert: ", dt)
        val
      }, finally = {
        if (exists("r", inherits = FALSE)) rm(r)
        unlink(tmp)
      })
      valid <- is.finite(raster_values)
      state$n[valid] <- state$n[valid] + 1L
      state$sum_t[valid] <- state$sum_t[valid] + t
      state$sum_y[valid] <- state$sum_y[valid] + raster_values[valid]
      state$sum_t2[valid] <- state$sum_t2[valid] + t^2
      state$sum_ty[valid] <- state$sum_ty[valid] + t * raster_values[valid]
      state$last_i <- i
      rm(raster_values)
      
      if (i %% 12L == 0L || i == length(dates)) {
        saveRDS(state, checkpoint_path, compress = FALSE)
        message("Monate verarbeitet: ", i, "/", length(dates))
        gc(verbose = FALSE)
      }
    }
  }
  
  den <- state$n * state$sum_t2 - state$sum_t^2
  slope <- rep(NA_real_, length(state$n))
  valid <- state$n >= 2L & is.finite(den) & den != 0
  slope[valid] <- (state$n[valid] * state$sum_ty[valid] -
                     state$sum_t[valid] * state$sum_y[valid]) / den[valid]
  result <- state$grid |>
    mutate(slope = slope) |>
    filter(is.finite(slope))
  attr(result, "slope_unit") <- "degC/year"
  attr(result, "period") <- paste0(lubridate::year(dates[1]), "-", lubridate::year(tail(dates, 1)))
  saveRDS(result, path, compress = "xz")
  unlink(checkpoint_path)
  message("Gespeichert: ", path, " (", nrow(result), " Rasterzellen)")
  invisible(path)
}

aggregate_grid <- function(slopes, elevation, resolution_m) {
  bin_xy <- function(df, value_name) {
    df |>
      transmute(
        X = round((X - 500) / resolution_m) * resolution_m + 500,
        Y = round((Y - 500) / resolution_m) * resolution_m + 500,
        value = .data[[value_name]]
      ) |>
      filter(is.finite(value)) |>
      group_by(X, Y) |>
      summarise(value = mean(value), .groups = "drop")
  }
  s <- bin_xy(slopes, "slope") |> rename(slope = value)
  e <- bin_xy(elevation, "altitude") |> rename(altitude = value)
  inner_join(s, e, by = c("X", "Y"))
}

prepare <- function(force = FALSE) {
  # Keine Internet-Abfragen beim App-Start: Metadaten werden hier lokal erzeugt.
  message("Pruefe GeoSphere-Stationsmetadaten...")
  prepare_station_metadata()
  
  prepared_path <- file.path("data", "geovis_precomputed.rds")
  if (!force && file.exists(prepared_path)) {
    expected <- c("grid", "altitude_500m", "altitude_effect",
                  "gam_prediction", "slope_stats", "slope_findings", "surface")
    names_prepared <- tryCatch(names(readRDS(prepared_path)), error = function(e) NULL)
    if (all(expected %in% names_prepared)) {
      message("Bereits vorbereitet: ", prepared_path,
              " (force = TRUE zum Neuaufbau).")
      return(invisible(prepared_path))
    }
  }
  
  create_slopes("slopes.rds")
  prepare_elevation("slopes.rds", "df_elevation.rds")
  message("Lese SPARTACUS-Steigungen und Hoehen ein...")
  slopes <- readRDS("slopes.rds")
  elevation <- readRDS("df_elevation.rds")
  if (!all(c("X", "Y", "slope") %in% names(slopes))) {
    stop("slopes.rds benoetigt X, Y, slope")
  }
  if (!all(c("X", "Y", "altitude") %in% names(elevation))) {
    stop("df_elevation.rds benoetigt X, Y, altitude")
  }
  if (!is.null(attr(slopes, "slope_unit")) &&
      !identical(attr(slopes, "slope_unit"), "degC/year")) {
    stop("Die gespeicherten Slopes sind nicht in degC/year")
  }
  if (median(abs(slopes$slope), na.rm = TRUE) > 0.2) {
    stop("Auffaellig hohe Slopes. Bitte die Zeiteinheit kontrollieren")
  }
  slopes <- slopes |> select(X, Y, slope)
  elevation <- elevation |> select(X, Y, altitude)
  
  grid <- aggregate_grid(slopes, elevation, 1000L)
  rm(slopes, elevation)
  gc(verbose = FALSE)
  if (nrow(grid) < 100L) stop("Zu wenige Rasterzellen nach dem Zusammenfuehren")
  
  message("Berechne lineare Modelle...")
  model1 <- lm(slope ~ altitude, data = grid)
  model2 <- lm(slope ~ altitude + X + Y, data = grid)
  effect_raw <- unname(coef(model1)["altitude"] * 1000)
  effect_spatial <- unname(coef(model2)["altitude"] * 1000)
  reduction <- if (is.finite(effect_raw) && effect_raw != 0) {
    (1 - abs(effect_spatial / effect_raw)) * 100
  } else NA_real_
  
  grid$residual_altitude <- unname(residuals(model1))
  slope_stats <- paste0(
    "Covariance: ", round(cov(grid$altitude, grid$slope), 4),
    " | Correlation: ", round(cor(grid$altitude, grid$slope), 3),
    " | R² Altitude: ", round(summary(model1)$r.squared, 3),
    " | R² Altitude + X/Y: ", round(summary(model2)$r.squared, 3)
  )
  rm(model1, model2)
  gc(verbose = FALSE)
  
  message("Berechne raeumliches GAM lokal...")
  model_gam <- mgcv::bam(
    slope ~ s(altitude, k = 10) + s(X, Y, k = 30),
    data = grid,
    method = "fREML",
    discrete = TRUE
  )
  altitude_pred <- tibble(
    altitude = seq(min(grid$altitude), max(grid$altitude), length.out = 300),
    X = median(grid$X),
    Y = median(grid$Y)
  )
  pred <- predict(model_gam, newdata = altitude_pred,
                  type = "terms", terms = "s(altitude)", se.fit = TRUE)
  gam_prediction <- altitude_pred |>
    mutate(
      fit = as.numeric(pred$fit),
      se = as.numeric(pred$se.fit),
      lower = fit - 1.96 * se,
      upper = fit + 1.96 * se
    )
  slope_stats <- paste0(slope_stats,
                        " | GAM explained deviance: ",
                        round(summary(model_gam)$dev.expl * 100, 1), "%")
  slope_findings <- paste0(
    "The raw altitude effect is ", round(effect_raw, 5),
    " °C/year per 1000m. After controlling for X and Y it is ",
    round(effect_spatial, 5), " °C/year per 1000m, a change of ",
    round(reduction, 1), "% in absolute magnitude. The GAM provides a flexible nonlinear estimate."
  )
  rm(model_gam, pred)
  gc(verbose = FALSE)
  
  altitude_500m <- grid |>
    mutate(altitude_group = floor(altitude / 500) * 500) |>
    group_by(altitude_group) |>
    summarise(
      mean_slope = mean(slope),
      median_slope = median(slope),
      n = n(),
      .groups = "drop"
    )
  altitude_effect <- tibble(
    model = c("Altitude only", "Altitude + X/Y"),
    effect = c(effect_raw, effect_spatial)
  )
  
  message("Erzeuge 3D-Raster...")
  surface_grid <- grid |>
    transmute(
      X = round((X - 500) / 1000) * 1000 + 500,
      Y = round((Y - 500) / 1000) * 1000 + 500,
      altitude, slope
    ) |>
    group_by(X, Y) |>
    summarise(altitude = mean(altitude), slope = mean(slope), .groups = "drop")
  x <- sort(unique(surface_grid$X))
  y <- sort(unique(surface_grid$Y))
  z_altitude <- matrix(NA_real_, nrow = length(y), ncol = length(x))
  z_slope <- matrix(NA_real_, nrow = length(y), ncol = length(x))
  ix <- match(surface_grid$X, x)
  iy <- match(surface_grid$Y, y)
  z_altitude[cbind(iy, ix)] <- surface_grid$altitude
  z_slope[cbind(iy, ix)] <- surface_grid$slope
  
  dir.create("data", showWarnings = FALSE, recursive = TRUE)
  result <- list(
    grid = grid,
    altitude_500m = altitude_500m,
    altitude_effect = altitude_effect,
    gam_prediction = gam_prediction,
    slope_stats = slope_stats,
    slope_findings = slope_findings,
    surface = list(x = x, y = y, altitude = z_altitude, slope = z_slope)
  )
  saveRDS(result, prepared_path, compress = "xz")
  message("Fertig: ", prepared_path)
  invisible(prepared_path)
}

prepare()
