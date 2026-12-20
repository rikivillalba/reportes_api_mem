# Auxiliar

trunc_hours <- function(x, tz = "UTC") {
  as.POSIXct(
    floor(as.numeric(x) / 3600) * 3600, 
    origin = "1970-01-01", 
    tz = tz
  )
}

fetch_NCEII <- function(year_i, path = ".") {
  base <- "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/"
  path_fmt <- sprintf("hourly/access/by-year/%s/psv/", year_i)
  file <- sprintf("GHCNh_ARI0000SAEZ_%s.psv", year_i)
  url <- paste0(base, path_fmt, file)
  destfile <- file.path(path, file)
  if (!file.exists(destfile)) {
    download.file(url, destfile)
  }
  message("Downloaded ", url, " to ", destfile)
  destfile
}

fread_single_file <- function(file, DATE = "DATE", TMP = "TMP", tz) {
  fmts = c("%Y-%m-%dT%H:%M:%0S", "%Y-%m-%d %H:%M:%0S")
  h <- fread(
    file = file,
    select = c(DATE, TMP),
    colClasses = if (!identical(tz, "UTC")) list(character = DATE),
    col.names = c("DATE", "TMP")
  )
  if (h[, is.character(DATE)]) {
    h[, DATE := as.POSIXct(DATE, tryFormats = fmts, tz = tz)]
  }
  setkeyv(h, "DATE")
}

# leer archivos truncar a hora y promediar por hora
fread_all <- function(pattern, DATE, TMP, tz = "UTC") {
  files <- unlist(lapply(pattern, \(p) sort(dir(pattern = p))))
  dt <- data.table()
  if (!length(files)) {
    return(dt)
  }
  for (f in files) {
    h <- fread_single_file(f, DATE = DATE, TMP = TMP, tz = tz) |> 
      _[!is.na(TMP) & TMP < 60 & TMP > -30] |>
      _[, DATE := trunc_hours(DATE, tz = tz)] |>
      _[, by = .(DATE), .(TMP = mean(TMP, na.rm = TRUE))] 
    dt <- rbindlist(list(dt, h))
  }
  unique(setkeyv(dt, "DATE"), by = "DATE", fromLast = TRUE)
}

# Usa modelo con constante global.
# Otro MODELO CON AÑOS COMO EFECTOS FIJOS :
# model <- gamlss(
#   T.med ~ pbc(LTM_yday, 5) + factor(LTM_year) + 0,
#   sigma.formula = ~ pbc(LTM_yday, 5), data = temp3)
plot_temperaturas <- function(
  temps_all, 
  local_tz, 
  days_ahead = 45L, 
  n_yrs = 1L
) {
  # Ojo al convertir fechas desde oct-2008 hasta mar-2009 (cambio de horario
  # https://www.ambito.com/informacion-general/la-argentina-dos-horarios-distintos-n3522573
  fecha_max <- temps_all[, max(DATE)]

  temp3 <- temps_all[
    DATE <= fecha_max,
    keyby = .(FECHA = as.IDate(DATE, tz = local_tz)),
    .(
      T.max = max(TMP),
      T.min = min(TMP),
      T.med = mean(TMP),
      H.max = DATE[which.max(TMP)],
      H.min = DATE[which.min(TMP)]
    )
  ]

  temp3[, LTM_yday := floor(-(.N:1 + days_ahead) %% (365.25 * n_yrs) + 1L)]
  temp3[, LTM_yday := floor(-(.N:1 + days_ahead) %% (365.25 * n_yrs) + 1L)]
  temp3[, LTM_year := floor(-(.N:1 + days_ahead) %/% (365.25 * n_yrs) + 1L)]
  temp3[, LTM_fecha := FECHA[.N] - LTM_yday[.N] + LTM_yday]
  temp3[, LTM_yday_last := (-(.N:1L) %% floor(365.25 * n_yrs) + 1L)]
  temp3[, LTM_year_last := (-(.N:1L) %/% floor(365.25 * n_yrs) + 1L)]
  temp3[, LTM_fecha_last := FECHA[.N] - LTM_yday_last[.N] + LTM_yday_last]

  temp3_range <- temp3[LTM_year < 0, by = LTM_fecha, .(
    T.med.inf = mean(T.med) - 1.96 * sd(T.med),
    T.med.sup = mean(T.med) + 1.96 * sd(T.med),
    T.med.med = mean(T.med)
  )]

  # MODELO CON CONSTANTE GLOBAL.
  model <- gamlss(
    T.med ~ pbc(LTM_yday, 5),
    sigma.formula = ~ pbc(LTM_yday, 5), data = temp3
  )
  # temp3.gamlss <-
  #   predictAll(model, data = temp3, newdata = temp3[LTM_year == 0]) |>
  #   as.data.table() |>
  #   cbind(temp3[LTM_year == 0])
  temp3.fake <- data.table(
    LTM_yday = 1:366,
    LTM_fecha = temp3[LTM_yday == 1, LTM_fecha][1] + 1:366 - 1,
    LTM_year = 0
  )
  
  temp3[LTM_year == 0, `shape_color` := "Año actual"]
  temp3.gamlss <- cbind(
    temp3.fake,
    as.data.table(predictAll(model, data = temp3, newdata = temp3.fake))
  ) 
  
  temp3.gamlss[, `> 95% hist.` := mu + 1.96 * sigma]
  temp3.gamlss[, `< 95% hist.` := mu - 1.96 * sigma]
  
  lvls <- c(
    frio = "más fresco que la tendencia",
    calor = "más cálido que la tendencia"
  )

  temp3.loess <- temp3[tail(seq(.N), 366L * 1.3 - days_ahead)]
  temp3.loess[, T.trend := predict(loess(T.med ~ as.numeric(FECHA), span = .2))]

  temp3.loess[, T.lag := shift(T.med, type = "lag")]
  temp3.loess[, T.diff := T.med - T.lag]
  temp3.loess |>
    _[, T.med_var := factor(fifelse(T.med - T.lag > 0, "sube", "baja"))] |>
    _[T.med_var == "sube", let(ymin = T.lag, ymax = T.med)] |>
    _[T.med_var == "baja", let(ymax = T.lag, ymin = T.med)]

  temp3.loess |>
    _[T.med <= T.trend, T.med_grp := factor(lvls["frio"], lvls)] |>
    _[T.med > T.trend, T.med_grp := factor(lvls["calor"], lvls)]
  
  plt <- 
    ggplot(temp3, aes(x = LTM_fecha, y = T.med)) +
      geom_point(
        aes(y = T.med, fill = year(FECHA), color = shape_color), 
#        color = "#FFFFFF00", 
        shape = 21
      ) +
      geom_line(
        aes(y = T.trend, color = "Media suavizada"),
        data = temp3.loess[LTM_year == 0],
        linewidth = 1.25, 
        linetype = "dashed"
      ) +
    # + geom_rect(
    #   data = temp3.loess[LTM_year == 0],
    #   aes(ymin = ymin, ymax = ymax, width = 0.65, fill = T.med_var),
    #   linewidth = 0.05, alpha = 0.7,show.legend = FALSE
    # ) +
    geom_line(
      aes(y = T.med_hist, color = `Umbral 95%`), 
      data = melt(
        temp3.gamlss, 
        measure.vars = c("< 95% hist.", "> 95% hist."),
        variable.name = "Umbral 95%", value.name = "T.med_hist"
      ),
      linewidth = 1.25, 
      linetype = "longdash"
    ) +
#    scale_fill_gradient(start = 1, end = 0.8, guide = "none") +
    scale_color_manual(
      values = c(
        `< 95% hist.` = "#80B1D3", 
        `> 95% hist.` = "#FB8072",
        `Media suavizada` = "#563265",
        `Año actual` = "#392143"
      ),
      breaks = c("Año actual", "Media suavizada", "< 95% hist.", "> 95% hist."),
      na.value = "#FFFFFF00",
      guide = guide_legend(title = "Ref.")
    ) +
    scale_fill_gradient(
      low = "#FFFFFF", 
      high = "#BFBFBF",
      guide = guide_colorbar(title = "Temp.\nhistóricas")
    ) +
#    scale_fill_manual(values = c(baja = "#80B1D3", sube = "#FB8072")) +
    scale_x_date(date_breaks = "2 week", date_labels = "%d-%b %y") +
    theme(
#      legend.title = element_blank(),
      axis.text.x = element_text(angle = 90, size = 12, vjust = 0.5),
      axis.text.y = element_text(size = 12),
      axis.title.y = element_text(size = 14),
      axis.title.x = element_blank(),
      axis.line = element_line(),
      panel.grid = element_line(colour = "#F0F0F0"),
      panel.background = element_blank()
    ) +
    labs(title = "Temperaturas históricas y último año móvil")
  plt
}

# ==== Start ====

library(data.table)
library(ggplot2)
library(gamlss)

local_tz <- "America/Argentina/Buenos_Aires"
min_date <- as.POSIXct(as.POSIXct("2008-01-01", tz = local_tz), tz = "UTC")
plt_filename <- "temp_comparada.png"

# cargar y compilar historia
# las fechas de temp_???.csv son UTC
# (solo hay que cambiar tz no restar horas)
temps_all <- local({
  temps_hist <- fread_all(
    pattern = c("^temp_\\d{3}[.]csv$"),
    DATE = "DATE", 
    TMP = "TMP"
  )
  temps_rest <- fread_all(
    pattern = c(
      "^demanda_diaria_GBA[.]txt$", 
      "^demanda_diaria_GBA_\\d{3}[.]txt$"
    ),
    DATE = "fecha", 
    TMP = "temp"
  )
  # https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/doc/ghcnh_DOCUMENTATION.pdf
  temps_ncei <- fread_all(
    pattern = c("^GHCNh_ARI0000SAEZ_\\d{4}[.]psv$"),
    DATE = "DATE", 
    TMP = "temperature"
  )

  rbindlist(list(temps_hist, temps_ncei, temps_rest)) |>
    _[!duplicated(DATE, fromLast = TRUE)] |>
    setkeyv("DATE")
})

# escribir historia en disco
local({
  chunk_size <- 50000
  N <- temps_all[,.N]
  for (i in seq_len(ceiling(N / chunk_size))) {
    fwrite(
      temps_all[((i - 1L) * chunk_size + 1L):min(i * chunk_size, N)],
      file = sprintf("temp_%03d.csv", i),
      sep = ",",
      quote = FALSE,
      row.names = FALSE
    )
  }
})

# normalizar temps_all
temps_all <- local({
  r <- temps_all[, range(DATE)]
  dts <- data.table(DATE = seq.POSIXt(r[1L], r[2L], by = "hour"))
  temps_all[dts, on = "DATE", by = .EACHI, .(TMP), roll = "nearest"]
})

if (temps_all[, any(diff(DATE) > 1L)]) {
  message("AVISO: Hay huecos en la historia de temperaturas")
}

plt <- plot_temperaturas(
  temps_all,
  local_tz = local_tz,
  days_ahead = 45L,
  n_yrs = 1L
)

png(plt_filename, width = 1600, height = 900, res = 144)
print(plt)
dev.off()


84679

dir(pattern = "temp_\\d{3}.csv$")
