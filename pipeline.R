# =====================================================================
# Suhdannetilanne - koko putki
# Lukee series.json, hakee sarjat (StatFin, Eurostat, EKP, FRED),
# laskee jokaiselle trendipoikkeaman (taso) ja sen muutoksen,
# kokonaisindikaattorin setin sisalla ja kirjoittaa clock.json.
# Aja: Rscript pipeline.R [series.json] [clock.json]
# Riippuvuudet: httr, jsonlite, stats (base).
# =====================================================================

suppressPackageStartupMessages({ library(httr); library(jsonlite) })
if (!l10n_info()$`UTF-8`)
  stop("Aja UTF-8-lokaalissa, esim. LANG=C.UTF-8 Rscript pipeline.R (muuten ä/ö rikkoutuvat)")

args     <- commandArgs(trailingOnly = TRUE)
CFG_PATH <- if (length(args) >= 1) args[1] else "series.json"
OUT_PATH <- if (length(args) >= 2) args[2] else "clock.json"

Z_FROM   <- 2010          # standardointi-ikkunan ja julkaisun alkuvuosi
LAMBDA   <- c(M = 129600, Q = 1600)  # trendi
LAMBDA_S <- c(M = 14,     Q = 1)     # kohinasuodin: poistaa alle ~12 kk syklit
TAIL_N   <- c(M = 6, Q = 4)
EXT_H    <- c(M = 12, Q = 4)  # ennustejatke ennen suodatusta (paatepisteongelma, Kaiser ja Maravall 1999)
TILE_N   <- 130           # markkinaruutujen paivahavainnot; sivu nayttaa niista viimeiset 3 kk
CACHE_DIR <- "cache"      # edelliset onnistuneet haut sarjoittain
STALE    <- character(0)  # sarjat, joiden data tuli valimuistista
STALE_OLD <- character(0) # ... ja valimuisti on yli STALE_DAYS vanha: vasta silloin tarkistushuomio (tilapaiset katkot eivat kaada ajoa)
STALE_DAYS <- 3
VALID_TXT <- ""
CHECKS   <- character(0)    # ajon tarkistusten huomiot (ks. lopun tarkistukset)
INTERP   <- list()          # sarjat, joiden sisalla puuttuvia arvoja interpoloitiin (yllatysindeksi kayttaa vain julkaistuja lukuja)
source("yllatys.R")         # yllatysindeksi (series.json: yllatys)

STATFIN  <- "https://pxdata.stat.fi/PXWeb/api/v1/fi/StatFin/"
EUROSTAT <- "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"
ECB      <- "https://data-api.ecb.europa.eu/service/data/"
FRED     <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id="
FRED_API <- "https://api.stlouisfed.org/fred/series/observations"   # virallinen rajapinta, avain ymparistomuuttujassa FRED_API_KEY (GitHubin salaisuus)
FRED_API_OK <- FALSE        # rajapintaa kaytettiin: ehtojen edellyttama huomautus Lahteet-osioon
BOF      <- "https://api.boffsaopendata.fi/v4/observations/"

# ---------------------------------------------------------------------
# Jaksot: "YYYY-MM" tai "YYYY-Qn" <-> kokonaislukuindeksi
# ---------------------------------------------------------------------
per_idx <- function(p, freq) {
  y <- as.integer(substr(p, 1, 4))
  if (freq == "M") y * 12 + as.integer(substr(p, 6, 7)) - 1
  else             y * 4  + as.integer(substr(p, 7, 7)) - 1
}
idx_per <- function(i, freq) {
  if (freq == "M") sprintf("%04d-%02d", i %/% 12, i %% 12 + 1)
  else             sprintf("%04d-Q%d",  i %/% 4,  i %% 4 + 1)
}

# EKP: edellisen ajon kayttamat osoitteet haetaan ajon alussa rinnakkain (ECB_PRE); muut haut kuten ennenkin.
# Palvelin vastaa uuteen kyselyyn hitaasti (5-60 s) koosta riippumatta, joten saman aineiston sarjat haetaan yhdella kyselylla.
ECB_PRE <- new.env(); ECB_LOG <- character()
get_text <- function(url) {
  if (startsWith(url, ECB)) { ECB_LOG <<- c(ECB_LOG, url); if (!is.null(ECB_PRE[[url]])) return(ECB_PRE[[url]]) }
  get_text_net(url)
}
# Osoitteet nippuihin: sama aineisto ja kysely, avaimet eroavat vain yhdessa ulottuvuudessa (SDMX: A+B+C)
ecb_niput <- function(u, enint = 20) {
  m <- regmatches(u, regexec("^(.*/data/[^/]+)/([^?]+)(\\?.*)$", u)); out <- list()
  for (g in split(seq_along(u), vapply(m, function(x) paste(x[2], x[4]), ""))) {
    left <- g
    while (length(left)) {
      k <- strsplit(vapply(m[left], `[`, "", 3), ".", fixed = TRUE); n <- length(k[[1]]); best <- left[1]; bp <- n
      if (length(left) > 1 && all(lengths(k) == n)) for (p in n:1) {   # eniten sarjoja yhdistava ulottuvuus
        sig <- vapply(k, function(x) paste(x[-p], collapse = "."), ""); w <- left[sig == names(which.max(table(sig)))]
        if (length(w) > length(best)) { best <- w; bp <- p } }
      best <- head(best, enint); kk <- do.call(rbind, strsplit(vapply(m[best], `[`, "", 3), ".", fixed = TRUE)); key <- kk[1, ]; key[bp] <- paste(unique(kk[, bp]), collapse = "+")
      x <- m[[best[1]]]; out <- c(out, list(list(url = paste0(x[2], "/", paste(key, collapse = "."), x[4]), osat = u[best], alku = paste0(basename(x[2]), ".", vapply(m[best], `[`, "", 3), ","))))
      left <- setdiff(left, best) } }
  out
}
# Nipun CSV takaisin sarjoittain (KEY-sarake ensimmaisena); sarja, jota vastauksessa ei ole, jaa pois ja haetaan erikseen
ecb_pura <- function(txt, nippu) {
  l <- strsplit(txt, "\r?\n")[[1]]; if (!length(l) || !startsWith(l[1], "KEY,")) return(list())
  z <- lapply(nippu$alku, function(a) l[startsWith(l, a)]); ok <- lengths(z) > 0
  setNames(lapply(z[ok], function(x) paste(c(l[1], x), collapse = "\n")), nippu$osat[ok])
}
get_text_net <- function(url) {
  px <- grepl("pxdata.stat.fi", url, fixed = TRUE)   # Tilastokeskus rajoittaa kyselytiheytta (429): odota rajoitusikkuna yli
  r <- RETRY("GET", url, timeout(40), times = if (px) 5 else 3, pause_base = if (px) 5 else 2, pause_min = if (px) 11 else 1, quiet = TRUE)
  stop_for_status(r)
  content(r, "text", encoding = "UTF-8")
}

# ---------------------------------------------------------------------
# Lahdeadapterit: kaikki palauttavat data.frame(date, value)
# ---------------------------------------------------------------------
is_time_px <- function(vals) any(grepl("^\\d{4}(M\\d{2}|Q\\d)$", vals))   # kk tai nelj.

# StatFin rajoittaa kyselyja (noin 30 / 10 s): taulujen metatiedot muistiin ja pieni tauko kyselyjen valiin
.px_meta <- new.env()
px_base_of <- function(s) {
  base <- if (is.null(s$db)) STATFIN else sub("StatFin/$", paste0(s$db, "/"), STATFIN)   # db: esim. StatFin_Passiivi (arkistotaulut)
  if (!is.null(s$px_base)) base <- s$px_base                                             # muu PxWeb-palvelu (esim. Verohallinto)
  base
}
# Muuttumattomat taulukot: PxWebin kansiolistaus kertoo kunkin taulukon paivitysajan (updated). Jos taulukko ei ole
# paivittynyt edellisen haun jalkeen, edellinen vastaus luetaan levylta (cache/px) eika Tilastokeskukselle tehda kyselya.
# Koskee kaikkia StatFin-hakuja (myos osasarjat ja kontribuutiolaskelmat). Varmistukset: PX_FULL=1 hakee kaiken,
# yli PX_MAX_D paivaa vanha tallenne haetaan aina uudelleen, ja jos listaus ei vastaa, haetaan normaalisti.
PX_DIR <- file.path(CACHE_DIR, "px"); PX_MAX_D <- 7; GT_MAX_D <- 7; LAM_SETTLE_D <- 8
.px_upd <- new.env(); PX_N <- c(haku = 0, levy = 0)
px_updated <- function(base, table) {
  dir <- dirname(table); key <- paste0(base, dir)
  if (is.null(.px_upd[[key]])) .px_upd[[key]] <- tryCatch({
      Sys.sleep(0.4); l <- fromJSON(get_text(paste0(base, if (dir == ".") "" else paste0(dir, "/"))), simplifyVector = FALSE)
      setNames(vapply(l, function(x) if (is.null(x$updated)) NA_character_ else x$updated, ""), vapply(l, function(x) x$id, ""))
    }, error = function(e) character(0))
  u <- .px_upd[[key]][basename(table)]
  if (length(u) == 1 && !is.na(u)) unname(u) else NULL
}
px_file <- function(base, s) {
  f <- tempfile(); writeLines(paste(base, s$table, toJSON(s$pick[order(names(s$pick))], auto_unbox = TRUE)), f)
  file.path(PX_DIR, paste0(unname(tools::md5sum(f)), ".csv"))
}
# lahteen ilmoittama taulukon paivitysaika (StatFin: kansiolistaus, Eurostat: vastauksen updated); sivulla vihjeessa sarjoille,
# joiden uusimman havainnon ilmestymispaivaa ei ole lokissa (seuranta alkoi 11/2026)
SRC_TUPD <- new.env()
upd_day <- function(u) tryCatch({ u <- sub("\\.\\d+", "", u); m <- regmatches(u, regexec("^(\\d{4}-\\d{2}-\\d{2})T(\\d{2}:\\d{2}:\\d{2})(Z|[+-]\\d{2}:?\\d{2})?$", u))[[1]]
  if (!length(m)) return(NA_character_)
  t0 <- as.POSIXct(paste(m[2], m[3]), tz = "UTC"); z <- m[4]
  if (nzchar(z) && z != "Z") { z <- gsub(":", "", z); t0 <- t0 - (as.integer(substr(z, 1, 1) == "+") * 2 - 1) * (as.integer(substr(z, 2, 3)) * 3600 + as.integer(substr(z, 4, 5)) * 60) }
  format(t0, "%Y-%m-%d", tz = "Europe/Helsinki") }, error = function(e) NA_character_)
fetch_statfin <- function(s) {
  base <- px_base_of(s)
  u0 <- px_updated(base, s$table); if (!is.null(u0)) SRC_TUPD[[paste0("px:", base, s$table)]] <- upd_day(u0)
  # tyonv: taulukon paivityspaiva ei aina muutu uuden kuukauden tullessa (24.11.2026: 12r5 sai lokakuun, paivays 16.10.), joten aina uusi haku
  upd <- if (identical(Sys.getenv("PX_FULL"), "1") || grepl("^tyonv/", s$table)) NULL else u0
  f <- px_file(base, s); fu <- paste0(f, ".u")
  if (!is.null(upd) && file.exists(f) && file.exists(fu)) {
    u <- readLines(fu, warn = FALSE)
    if (identical(u[1], upd) && difftime(Sys.time(), as.POSIXct(u[2]), units = "days") < PX_MAX_D) {
      PX_N["levy"] <<- PX_N["levy"] + 1; return(read.csv(f, colClasses = c("character", "numeric"))) }
  }
  x <- fetch_statfin_net(s, base); PX_N["haku"] <<- PX_N["haku"] + 1
  if (!is.null(upd)) { dir.create(PX_DIR, recursive = TRUE, showWarnings = FALSE)
    write.csv(x, f, row.names = FALSE); writeLines(c(upd, format(Sys.time(), "%Y-%m-%d %H:%M:%S")), fu) }
  x
}
fetch_statfin_net <- function(s, base) {
  if (is.null(.px_meta[[s$table]])) {
    Sys.sleep(0.8); .px_meta[[s$table]] <- fromJSON(get_text(paste0(base, s$table)), simplifyVector = FALSE)$variables }
  vars <- .px_meta[[s$table]]
  Sys.sleep(0.8)
  # muuttujakoodeissa on luokituksen paivays (esim. alue_23_20260101), joka vaihtuu luokituksen paivittyessa:
  # jos tarkkaa koodia ei loydy, kaytetaan valintaa, jonka koodi alkaa samalla tunnuksella
  stem <- function(x) sub("_\\d+_\\d{8}$", "", x)
  pick <- s$pick
  for (k in setdiff(names(pick), vapply(vars, function(v) v$code, ""))) {
    hit <- Filter(function(v) stem(v$code) == stem(k), vars)
    if (length(hit) != 1) stop("StatFin ", s$table, ": muuttujaa '", k, "' ei loydy")
    CHECKS <<- c(CHECKS, sprintf("%s: muuttuja %s -> %s (paivita series.json)", s$id, k, hit[[1]]$code))
    message("  HUOM ", s$table, ": ", k, " -> ", hit[[1]]$code); pick[[hit[[1]]$code]] <- pick[[k]]
  }
  q <- lapply(vars, function(v) {
    vals <- unlist(v$values)
    if (is_time_px(vals))
      return(list(code = v$code, selection = list(filter = "all", values = list("*"))))
    chosen <- if (!is.null(pick[[v$code]])) pick[[v$code]] else {
      message("  OLETUS ", v$code, " = ", vals[1]); vals[1] }
    if (!(chosen %in% vals)) stop("StatFin ", s$table, ": arvoa '", chosen, "' ei ole muuttujassa ", v$code)
    list(code = v$code, selection = list(filter = "item", values = list(chosen)))
  })
  body <- toJSON(list(query = q, response = list(format = "json-stat2")), auto_unbox = TRUE)
  r <- RETRY("POST", paste0(base, s$table), body = body, content_type_json(),
             timeout(40), times = 5, pause_base = 5, pause_min = 11, quiet = TRUE)   # 429: odota rajoitusikkuna yli
  stop_for_status(r)
  js <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  tcode <- names(js$dimension)[vapply(js$dimension,
             function(d) is_time_px(names(d$category$index)), logical(1))][1]
  idx <- unlist(js$dimension[[tcode]]$category$index)
  ord <- names(idx)[order(idx)]
  v <- js$value; v[vapply(v, is.null, logical(1))] <- NA
  data.frame(date = sub("Q", "-Q", sub("M", "-", ord)), value = as.numeric(unlist(v))[seq_along(ord)])
}

# Erittelysivut: yksi kysely, jossa usean muuttujan useita arvoja (sel: muuttuja -> koodit; aika aina kokonaan; valitsematon muuttuja = ensimmainen arvo).
# Palauttaa kuution (arvot, luokat); sarja poimitaan px_extract-funktiolla. Levyvalimuisti kuten fetch_statfin (taulukon updated-aika).
nz <- function(a, b) if (is.null(a)) b else a
fetch_px_cube <- function(table, sel, base = STATFIN) {
  upd <- if (identical(Sys.getenv("PX_FULL"), "1")) NULL else px_updated(base, table)
  u0 <- px_updated(base, table); if (!is.null(u0)) SRC_TUPD[[paste0("px:", base, table)]] <- upd_day(u0)
  f <- tempfile(); writeLines(paste(base, table, toJSON(sel[order(names(sel))], auto_unbox = FALSE)), f)
  fc <- file.path(PX_DIR, paste0("c_", unname(tools::md5sum(f)), ".rds")); fu <- paste0(fc, ".u")
  if (!is.null(upd) && file.exists(fc) && file.exists(fu)) { u <- readLines(fu, warn = FALSE)
    if (identical(u[1], upd) && difftime(Sys.time(), as.POSIXct(u[2]), units = "days") < PX_MAX_D) { PX_N["levy"] <<- PX_N["levy"] + 1; return(readRDS(fc)) } }
  if (is.null(.px_meta[[table]])) { Sys.sleep(0.8); .px_meta[[table]] <- fromJSON(get_text(paste0(base, table)), simplifyVector = FALSE)$variables }
  vars <- .px_meta[[table]]; Sys.sleep(0.8)
  q <- lapply(vars, function(v) { vals <- unlist(v$values)
    if (is_time_px(vals)) return(list(code = v$code, selection = list(filter = "all", values = list("*"))))
    s <- if (!is.null(sel[[v$code]])) as.character(unlist(sel[[v$code]])) else vals[1]
    miss <- setdiff(s, vals); if (length(miss)) stop("StatFin ", table, ": ", v$code, " ei sisalla: ", paste(miss, collapse = ", "))
    list(code = v$code, selection = list(filter = "item", values = as.list(s))) })
  body <- toJSON(list(query = q, response = list(format = "json-stat2")), auto_unbox = TRUE)
  r <- RETRY("POST", paste0(base, table), body = body, content_type_json(), timeout(60), times = 5, pause_base = 5, pause_min = 11, quiet = TRUE)
  stop_for_status(r); PX_N["haku"] <<- PX_N["haku"] + 1
  js <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  ids <- unlist(js$id); sz <- unlist(js$size)
  cats <- setNames(lapply(ids, function(d) { ix <- unlist(js$dimension[[d]]$category$index); names(ix)[order(ix)] }), ids)
  v <- js$value; v[vapply(v, is.null, logical(1))] <- NA
  C <- list(arr = array(as.numeric(unlist(v)), dim = rev(sz)), ids = ids, cats = cats)   # json-stat: viimeinen ulottuvuus nopeimmin vaihtuva
  if (!is.null(upd)) { dir.create(PX_DIR, recursive = TRUE, showWarnings = FALSE); saveRDS(C, fc); writeLines(c(upd, format(Sys.time(), "%Y-%m-%d %H:%M:%S")), fu) }
  C
}
px_extract <- function(C, pick) {
  ti <- which(vapply(C$cats, is_time_px, logical(1)))
  idx <- lapply(seq_along(C$ids), function(k) if (k == ti) seq_along(C$cats[[k]]) else { w <- pick[[C$ids[k]]]
    if (is.null(w)) 1 else { m <- match(as.character(w), C$cats[[k]]); if (is.na(m)) stop("px_extract: ", C$ids[k], " = ", w); m } })
  data.frame(date = sub("Q", "-Q", sub("M", "-", C$cats[[ti]])), value = as.numeric(do.call(`[`, c(list(C$arr), rev(idx)))))
}
# kansantalouden tilinpidon osaerat: dim-luokat x sisallot (fix: muut kiinteat valinnat); "<koodi>|<sisalto>" -> data.frame
fetch_px_multi <- function(table, dim, codes, ccs, fix = list()) {
  sel <- c(fix, setNames(list(codes, ccs), c(dim, "contentscode"))); C <- fetch_px_cube(table, sel); out <- list()
  for (a in codes) for (b in ccs) out[[paste(a, b, sep = "|")]] <- px_extract(C, c(fix, setNames(list(a, b), c(dim, "contentscode"))))
  out
}

fetch_eurostat <- function(s, geo = "FI") {
  if (!is.null(s$geo)) geo <- s$geo                  # vertailumaat (esim. SE, DE, EA)
  pick <- c(s$pick, geo = geo)
  qs <- paste(sprintf("%s=%s", names(pick), unlist(pick)), collapse = "&")
  js <- fromJSON(get_text(paste0(EUROSTAT, s$ds, "?format=JSON&lang=EN&", qs)),
                 simplifyVector = FALSE)
  if (!is.null(js$updated)) SRC_TUPD[[paste0("es:", s$ds)]] <- upd_day(js$updated)
  extra <- setdiff(names(js$dimension), c("time", names(pick)))
  for (d in extra)
    if (length(js$dimension[[d]]$category$index) > 1)
      stop("Eurostat ", s$ds, ": dimensio '", d, "' valitsematta")
  tidx <- unlist(js$dimension$time$category$index)
  codes <- names(tidx)[order(tidx)]
  vals <- vapply(tidx[codes], function(p) {
    x <- js$value[[as.character(p)]]; if (is.null(x)) NA_real_ else as.numeric(x)
  }, numeric(1))
  data.frame(date = codes, value = unname(vals))
}

fetch_ecb <- function(s) {
  d <- read.csv(text = get_text(sprintf("%s%s/%s?format=csvdata&detail=dataonly%s", ECB, s$flow, s$key,
                                        if (is.null(s$start)) "" else paste0("&startPeriod=", s$start))))
  d <- data.frame(date = d$TIME_PERIOD, value = as.numeric(d$OBS_VALUE))
  if (all(grepl("^\\d{4}-W\\d{2}$", d$date))) {      # viikkodata (esim. Eurojarjestelman tase): viikon perjantai paivamaaraksi
    y <- as.integer(substr(d$date, 1, 4)); w <- as.integer(substr(d$date, 7, 8))
    j4 <- as.Date(sprintf("%d-01-04", y)); mon <- j4 - (as.integer(format(j4, "%u")) - 1) + 7 * (w - 1)
    d$date <- format(mon + 4, "%Y-%m-%d") }
  if (!isTRUE(s$daily) && all(nchar(d$date) == 10)) {   # paivadata -> kuukauden viimeinen havainto
    d <- d[order(d$date), ]; m <- substr(d$date, 1, 7)
    d <- data.frame(date = unique(m), value = tapply(d$value, m, function(v) tail(v, 1))[unique(m)])
  }
  d
}

# Maailmanpankin raaka-ainehinnat (Pink Sheet, CC BY 4.0): kuukausitiedosto, jonka osoite vaihtuu kuukausittain,
# joten linkki haetaan Commodity Markets -sivulta. Tiedosto ladataan kerran ajoa kohden.
WB_PAGE <- "https://www.worldbank.org/en/research/commodity-markets"
.wb <- new.env()
wb_sheet <- function(sheet) {
  if (is.null(.wb$file)) {
    html <- get_text(WB_PAGE)
    url <- regmatches(html, regexpr("https://thedocs\\.worldbank\\.org[^\"']*CMO-Historical-Data-Monthly\\.xlsx", html))
    if (!length(url)) stop("Maailmanpankki: kuukausitiedoston linkkia ei loydy sivulta")
    f <- tempfile(fileext = ".xlsx"); r <- RETRY("GET", url, write_disk(f, overwrite = TRUE), timeout(120), times = 3, quiet = TRUE)
    stop_for_status(r); .wb$file <- f; message("  Maailmanpankki: ", basename(dirname(dirname(url))))
  }
  if (is.null(.wb[[sheet]])) .wb[[sheet]] <- as.data.frame(readxl::read_excel(.wb$file, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  .wb[[sheet]]
}
fetch_wb <- function(s) {
  x <- wb_sheet(if (is.null(s$sheet)) "Monthly Prices" else s$sheet)
  clean <- function(v) gsub("\\s+", " ", trimws(gsub("\\*", "", v)))
  hdr <- x[1:12, , drop = FALSE]
  col <- which(vapply(seq_along(hdr), function(j) any(clean(hdr[[j]]) == clean(s$series), na.rm = TRUE), logical(1)))
  if (length(col) != 1) stop("Maailmanpankki: sarakkeita '", s$series, "' loytyi ", length(col))
  rows <- grepl("^\\d{4}M\\d{2}$", x[[1]])
  data.frame(date = sub("M", "-", x[[1]][rows]), value = suppressWarnings(as.numeric(x[[col]][rows])))
}

# Excel-tiedosto verkosta (esim. Caldara ym. kauppapoliittisen epavarmuuden indeksi): valilehti, paivays- ja arvosarake
.xlsx_memo <- new.env()                          # sama tiedosto useammalle sarjalle (esim. GPR: maailma ja Suomi) haetaan kerran
fetch_xlsx <- function(s) {
  if (is.null(.xlsx_memo[[s$url]])) {
    f <- tempfile(fileext = paste0(".", tools::file_ext(s$url))); r <- RETRY("GET", s$url, write_disk(f, overwrite = TRUE), timeout(120), times = 3, quiet = TRUE)
    stop_for_status(r); .xlsx_memo[[s$url]] <- f }
  x <- as.data.frame(readxl::read_excel(.xlsx_memo[[s$url]], sheet = s$sheet, guess_max = 10000))
  d <- as.Date(x[[s$date_col]]); v <- suppressWarnings(as.numeric(x[[s$value_col]]))
  ok <- !is.na(d) & !is.na(v)
  data.frame(date = format(d[ok], "%Y-%m"), value = v[ok])
}

# FRED: ensisijaisesti virallinen rajapinta, koska kuvaajien CSV-osoite vastaa GitHubin ajokoneille ajoittain 403 (21.12.2026).
# Ilman avainta tai rajapinnan virheessa CSV-osoite. fred_avg: paivasarjan kuukausikeskiarvo. Avainta ei kirjoiteta lokiin eika virheilmoituksiin.
fetch_fred_api <- function(s, key) {
  q <- list(series_id = s$fred_id, file_type = "json", api_key = key)
  if (isTRUE(s$fred_avg)) q <- c(q, frequency = "m", aggregation_method = "avg")
  r <- tryCatch(RETRY("GET", FRED_API, query = q, timeout(40), times = 3, pause_base = 2, quiet = TRUE, terminate_on = c(400, 401, 403)), error = function(e) stop("ei yhteytta", call. = FALSE))
  if (status_code(r) != 200) stop("HTTP ", status_code(r), call. = FALSE)
  o <- fromJSON(content(r, "text", encoding = "UTF-8"))$observations
  if (!is.data.frame(o) || !nrow(o)) stop("ei havaintoja", call. = FALSE)
  data.frame(d = o$date, v = o$value)
}
fetch_fred <- function(s) {
  key <- trimws(Sys.getenv("FRED_API_KEY"))
  d <- if (nzchar(key)) tryCatch({ x <- fetch_fred_api(s, key); FRED_API_OK <<- TRUE; x },
    error = function(e) { message("  FRED-rajapinta ", s$fred_id, ": ", conditionMessage(e), ", kokeillaan CSV-osoitetta"); NULL })
  if (is.null(d)) d <- read.csv(text = get_text(paste0(FRED, s$fred_id, if (isTRUE(s$fred_avg)) "&fq=Monthly&fam=avg" else "")))
  d <- data.frame(date = substr(d[[1]], 1, if (isTRUE(s$daily)) 10 else 7), value = suppressWarnings(as.numeric(d[[2]])))
  if (isTRUE(s$fred_avg)) d <- d[!is.na(d$value), ]   # kesken oleva kuukausi tyhja
  d
}

fetch_bof <- function(s) {                       # Suomen Pankki, avoin data v4
  js <- fromJSON(get_text(sprintf("%s%s?seriesName=%s&pageSize=10000", BOF, s$dataset, s$key)),
                 simplifyVector = FALSE)
  obs <- js$items[[1]]$observations
  pc  <- vapply(obs, function(o) o$periodCode, character(1))           # esim. "1997M9"
  data.frame(date  = sprintf("%s-%02d", substr(pc, 1, 4), as.integer(sub("^\\d{4}M", "", pc))),
             value = vapply(obs, function(o) if (is.null(o$value)) NA_real_ else as.numeric(o$value), numeric(1)))
}

# HICP:n vuosimuutoksen kontribuutiot (%-yks.) Eurostatin indekseista ja painoista.
# Ketjutettu indeksi: pi = (A - 1) * B + (B - 1), A = I_t / I_Dec(y-1), B = I_Dec(y-1) / I_t-12;
# erat painoilla w_y ja w_y-1. Tasmaa Tilastokeskuksen julkaisemiin vaikutuksiin (YKHI) ~0,002 %-yks.
.hicp_memo <- new.env()
hicp_get <- function(ds, pick) {
  key <- paste(ds, unlist(pick), collapse = "_")
  if (is.null(.hicp_memo[[key]])) .hicp_memo[[key]] <- fetch_eurostat(list(ds = ds, pick = pick))
  .hicp_memo[[key]]
}
fetch_hicp_ctrb <- function(s) {
  idx <- function(code) { d <- hicp_get("prc_hicp_minr", list(coicop18 = code, unit = "I25")); setNames(d$value, d$date) }
  wts <- function(code) { d <- hicp_get("prc_hicp_iw", list(coicop18 = code, statinfo = "IW")); setNames(d$value, d$date) }
  it <- idx("TOTAL"); dates <- names(it)
  y <- as.integer(substr(dates, 1, 4)); m <- as.integer(substr(dates, 6, 7))
  ym <- function(y, m) sprintf("%04d-%02d", y, m)
  t12 <- ym(y - 1, m); D <- ym(y - 1, 12); D2 <- ym(y - 2, 12)
  if (s$coicop18 == "TOTAL") return(data.frame(date = dates, value = unname(100 * (it[dates] / it[t12] - 1))))
  ix <- idx(s$coicop18)[dates]; names(ix) <- dates
  wt <- wts("TOTAL"); wx <- wts(s$coicop18); w <- wx / wt[names(wx)]
  w1 <- w[as.character(y)]; w0 <- w[as.character(y - 1)]
  B <- it[D] / it[t12]; den <- it[t12] / it[D2]
  v <- 100 * (w1 * (ix[dates] / ix[D] - 1) * B + w0 * (ix[D] - ix[t12]) / ix[D2] / den)
  data.frame(date = dates, value = unname(v))
}

# BKT:n kysyntaerien kontribuutiot vuosikasvuun (%-yks.) Tilastokeskuksen neljannesvuositilinpidosta.
# Vuosiketjutus: erat edellisen vuoden hinnoin = viitevuoden volyymi * edellisen vuoden implisiittinen hinta.
# c_i = 100 * (X_i,t - X_i,t-4) * P_i,y-1 / (Y_t-4 * P_Y,y-1); tasmaa Eurostatin kontribuutioihin ~0,01 %-yks.
.ntp_memo <- new.env()
# ctr_table/ctr_dim/ctr_fix: muu taulu ja eriteltava ulottuvuus (esim. toimialat taulusta 132g, arvonlisays B1GPH),
# ctr_tot: kokonaiseran valinta (oletus BKT taulusta 132h). Osien summa + jaannos = kokonaiseran kasvu.
fetch_ntp_ctrb <- function(s) {
  tb <- if (is.null(s$ctr_table)) "ntp/132h.px" else s$ctr_table; dim <- if (is.null(s$ctr_dim)) "taloustoimi_1_20180101" else s$ctr_dim
  getp <- function(pk, cc) { key <- paste(tb, paste(names(pk), unlist(pk), collapse = ","), cc)
    if (is.null(.ntp_memo[[key]])) .ntp_memo[[key]] <- fetch_statfin(list(table = tb, pick = c(pk, list(contentscode = cc))))
    d <- .ntp_memo[[key]]; setNames(d$value, d$date) }
  get <- function(i, cc) if (identical(i, "__tot") && !is.null(s$ctr_tot)) getp(s$ctr_tot, cc) else
    getp(c(s$ctr_fix, setNames(list(i), dim)), cc)
  pbar <- function(i) { c1 <- get(i, "tyopcp"); v1 <- get(i, "tyopvv2015")[names(c1)]; yy <- substr(names(c1), 1, 4)
    p <- tapply(c1, yy, sum) / tapply(v1, yy, sum); p[tapply(!is.na(c1), yy, sum) < 4] <- NA; p }
  tot <- if (!is.null(s$ctr_tot)) "__tot" else if (is.null(s$total)) "B1GMH" else s$total   # kokonaiserä: BKT tai kysyntäerä (esim. vienti), jonka kasvua osat selittävät
  Y <- get(tot, "tyopvv2015"); dates <- names(Y); y <- as.integer(substr(dates, 1, 4))
  t0 <- sprintf("%d%s", y - 1, substr(dates, 5, 7)); py <- as.character(y - 1)
  if (isTRUE(s$contrib_total)) return(data.frame(date = dates, value = unname(100 * (Y[dates] / Y[t0] - 1))))
  PY <- pbar(tot); v <- 0
  for (k in seq_along(s$items)) {
    X <- get(s$items[[k]], "tyopvv2015"); P <- pbar(s$items[[k]]); sg <- if (is.null(s$signs)) 1 else s$signs[[k]]
    v <- v + sg * 100 * (X[dates] - X[t0]) * P[py] / (Y[t0] * PY[py])
  }
  data.frame(date = dates, value = unname(v))
}

# kotitalouksien kaytettavissa olevan reaalitulon (S14, B6N) kasvu ja osatekijoiden kasvuvaikutukset, %-yks.:
# neljan neljanneksen summat, vuosimuutos. Palkansaajakorvaukset jaetaan palkansaajien tehtyihin tyotunteihin ja
# keskiansioon tyotuntia kohden; hinta = yksityisen kulutuksen deflaattori (reaali- ja nimellismuutoksen erotus).
.hhi <- new.env()
fetch_hhi_ctrb <- function(s) {
  if (is.null(.hhi$res)) {
    sk <- function(i) { d <- fetch_statfin(list(table = "ntp/15a6.px", pick = list(sektoriluokitus_7_20230101 = "S14", taloustoimi_1_20180101 = i, contentscode = "ntp-TASM")))
      setNames(d$value, d$date) }
    nt <- function(t, i, cc, extra = list()) { d <- fetch_statfin(list(table = t, pick = c(list(taloustoimi_1_20180101 = i), extra, list(contentscode = cc))))
      setNames(d$value, d$date) }
    X <- list(Y = sk("B6N"), W = sk("D1R"), B = sk("D62R"), T1 = sk("D5K"), T2 = sk("D61K"),
              cp = nt("ntp/132h.px", "P3KS14_S15", "tasmcp"), vv = nt("ntp/132h.px", "P3KS14_S15", "tasmvv2015"),
              H = nt("ntp/11tj.px", "E22", "ntp-TASM", list(toimiala_79_20180101 = "SSS")))
    dates <- sort(Reduce(intersect, lapply(X, names)))
    S4 <- lapply(X, function(x) as.numeric(stats::filter(x[dates], rep(1, 4), sides = 1)))
    L <- function(x) c(rep(NA, 4), head(x, -4))
    Y <- S4$Y; T <- S4$T1 + S4$T2; ly <- L(Y)
    c_w <- 100 * (S4$W - L(S4$W)) / ly; c_b <- 100 * (S4$B - L(S4$B)) / ly; c_t <- -100 * (T - L(T)) / ly
    g <- 100 * (Y / ly - 1); c_o <- g - c_w - c_b - c_t
    c_h <- 100 * L(S4$W) / ly * (S4$H / L(S4$H) - 1)
    P <- S4$cp / S4$vv; pi <- P / L(P) - 1; real <- 100 * ((1 + g / 100) / (1 + pi) - 1)
    .hhi$res <- data.frame(date = dates, real = real, whour = c_w - c_h, hours = c_h, benef = c_b, tax = c_t, other = c_o, price = real - g)
  }
  d <- .hhi$res; data.frame(date = d$date, value = d[[s$part]])
}

# BKT:n nimellinen vuosikasvu jaettuna volyymiin ja hintaan (deflaattori), tyopaivakorjattu; hinta = nimellinen - volyymi
.gnp <- new.env()
fetch_gdp_np <- function(s) {                      # tt: taloustoimi (oletus BKT; myos kysyntaerat, esim. P6K vienti)
  tt <- if (is.null(s$tt)) "B1GMH" else s$tt
  if (is.null(.gnp[[tt]])) {
    g <- function(cc) { d <- fetch_statfin(list(table = "ntp/132h.px", pick = list(taloustoimi_1_20180101 = tt, contentscode = cc))); setNames(d$value, d$date) }
    cp <- g("tyopcp"); vv <- g("tyopvv2015"); dates <- sort(intersect(names(cp), names(vv)))
    L <- function(x) c(rep(NA, 4), head(x, -4)); a <- cp[dates]; b <- vv[dates]
    nom <- 100 * (a / L(a) - 1); vol <- 100 * (b / L(b) - 1)
    .gnp[[tt]] <- data.frame(date = dates, nom = unname(nom), vol = unname(vol), price = unname(nom - vol))
  }
  d <- .gnp[[tt]]; data.frame(date = d$date, value = d[[s$part]])
}

# saumaus: sama sarja useasta taulusta (esim. perusvuoden vaihtuessa), osat jarjestyksessa, myohempi osa voittaa
# osan from/to rajaa jakson ("YYYY-MM"); tarkoitettu tasosarjoille kuten lukumaarille, ei indekseille
# kuluttajahintaindeksin (KHI) vuosimuutoksen vaikutukset (%-yks.) hyodykeryhmittain: perusvuosi 2015 (arkisto, -2025M12)
# ja 2025 (2026M01-) saumattuna; ryhma = hyodykkeiden vaikutusten summa etumerkein (terms), TOT = kokonaisindeksi
.khi_memo <- new.env()
fetch_khi_ctrb <- function(s) {
  get1 <- function(code) {
    if (is.null(.khi_memo[[code]])) {
      old <- fetch_statfin(list(id = paste0("khi_old_", code), db = "StatFin_Passiivi", table = "khi/statfinpas_khi_pxt_11xb_2025m12.px",
                                pick = list(`Hyödyke` = if (code == "TOT") "0" else code, Tiedot = "vuosivaikutus")))
      new <- fetch_statfin(list(id = paste0("khi_new_", code), table = "khi/15b5.px",
                                pick = list(coicop_46_20231201 = if (code == "TOT") "SSS" else code, contentscode = "vv_khi")))
      old <- old[old$date <= "2025-12" & !is.na(old$value), ]; new <- new[new$date >= "2026-01" & !is.na(new$value), ]
      .khi_memo[[code]] <- setNames(c(old$value, new$value), c(old$date, new$date)) }
    .khi_memo[[code]] }
  X <- lapply(names(s$terms), get1); dates <- Reduce(intersect, lapply(X, names))
  v <- Reduce(`+`, Map(function(x, w) w * x[dates], X, unlist(s$terms)))
  data.frame(date = dates, value = unname(v))[order(dates), ]
}

fetch_splice <- function(s) {
  parts <- lapply(seq_along(s$parts), function(k) { p <- modifyList(s$parts[[k]], list(id = paste0(s$id, "_osa", k)))
    x <- fetch_statfin(p)
    if (!is.null(p$from)) x <- x[x$date >= p$from, ]
    if (!is.null(p$to)) x <- x[x$date <= p$to, ]
    x[!is.na(x$value), ] })
  # chain: indeksit eri perusvuosilla ketjutetaan paallekkaisen jakson keskiarvolla (aiemmat osat uuteen tasoon)
  d <- Reduce(function(a, b) { if (isTRUE(s$chain)) { o <- intersect(a$date, b$date)
      if (!length(o)) stop(s$id, ": ketjutettavilla osilla ei paallekkaista jaksoa")
      a$value <- a$value * mean(b$value[b$date %in% o]) / mean(a$value[a$date %in% o]) }
    rbind(a[!(a$date %in% b$date), ], b) }, parts)
  d[order(d$date), ]
}

# STOXX-indeksit (esim. VSTOXX): paivatiedosto "pp.kk.vvvv;tunnus;arvo" -> kuukausikeskiarvo (vain paattyneet kuukaudet)
fetch_stoxx <- function(s) {
  x <- read.csv(text = get_text(s$url), sep = ";", colClasses = "character")
  d <- as.Date(x[[1]], "%d.%m.%Y"); v <- suppressWarnings(as.numeric(x[[3]])); ok <- !is.na(d) & !is.na(v)
  m <- format(d[ok], "%Y-%m"); a <- tapply(v[ok], m, mean); a <- a[names(a) < format(Sys.Date(), "%Y-%m")]
  data.frame(date = names(a), value = as.numeric(a))
}

# Valtiokonttorin avoin rajapinta (valtionvelka): JSON-lista, kentta 'field', suodatus 'filter' (esim. serial)
VK_API <- "https://api.tutkihallintoa.fi/central-government-debt/v1/"
.vk_memo <- new.env()
fetch_vk <- function(s) {
  if (is.null(.vk_memo[[s$path]])) .vk_memo[[s$path]] <- fromJSON(get_text(paste0(VK_API, s$path)), simplifyVector = FALSE)
  x <- .vk_memo[[s$path]]
  for (k in names(s$filter)) x <- Filter(function(r) identical(r[[k]], s$filter[[k]]), x)
  d <- data.frame(date = vapply(x, function(r) substr(r$date, 1, 7), ""), value = vapply(x, function(r) as.numeric(r[[s$field]]), 0))
  d[order(d$date), ]
}

# Valtiokonttori, kuntien ja hyvinvointialueiden neljannesvuosiraportointi (KKNR: kunnat ja kuntayhtymat, HHKNR: hyvinvointialueet,
# HUS-yhtyma ja Helsingin sote): raportoijakohtaiset JSON-dokumentit, kertymat vuoden alusta (euroa). Tunnuslukukoodit tarkistettu
# XBRL-versiota ja taksonomian summahierarkiaa (SBR-DPM) vasten 2023-2026. Raportoijakohtaiset poiminnat: pohja repossa
# (KT_SEED), uudet ja jalkikorjatut dokumentit haetaan ja talletetaan valimuistiin. Kausi mukaan vain, jos raportoijia on
# vahintaan 95 % edellisten neljan kauden mediaanista (keskeneraiset kaudet pois).
KT_REST <- "https://prodkuntarest.westeurope.cloudapp.azure.com/rest/v1/json/"
KT_CODES <- c(toimintakate = "5752390", vuosikate = "1400", inv = "1374", rahoitusosuudet = "1362", luovutustulot = "1001",
              luovutusvoitot = "779123", luovutustappiot = "849683", satunnaiset = "1164", sat_luovutusvoitot = "1654067",
              sat_luovutustappiot = "1710515", tuotot = "3319283", kulut = "3418067")
KT_SEED <- "data/kuntatalous_raportit.csv"; KT_FROM <- "2023C03"
.kt_memo <- new.env()
kt_docs <- function() {
  if (!is.null(.kt_memo$d)) return(.kt_memo$d)
  cf <- file.path(CACHE_DIR, "kuntatalous_raportit.csv")
  rd <- function(f) { x <- read.csv(f, colClasses = "character"); if (!all(names(KT_CODES) %in% names(x))) return(NULL)   # vanha sarakejako
    for (k in names(KT_CODES)) x[[k]] <- as.numeric(x[[k]]); x }
  b <- if (file.exists(cf)) rd(cf); if (is.null(b)) b <- rd(KT_SEED)
  al <- fromJSON(get_text(paste0(KT_REST, "aineistot")), simplifyVector = TRUE)$aineistot
  al <- al[al$raportointikokonaisuus %in% c("KKNR", "HHKNR") & al$raportointikausi >= KT_FROM, ]
  al <- al[order(al$hyvaksymispvm, decreasing = TRUE), ]
  al <- al[!duplicated(al[c("raportointikokonaisuus", "ytunnus", "raportointikausi")]), ]
  ka <- paste(al$raportointikokonaisuus, al$ytunnus, al$raportointikausi); kb <- paste(b$rk, b$ytunnus, b$kausi)
  todo <- al[!(paste(ka, al$hyvaksymispvm) %in% paste(kb, b$hyv)), ]
  if (nrow(todo) > 2500) { CHECKS <<- c(CHECKS, sprintf("kuntatalous: %d dokumenttia haettavana, haetaan 2500", nrow(todo))); todo <- todo[order(todo$raportointikausi, decreasing = TRUE)[1:2500], ] }
  if (nrow(todo)) {
    message("  kuntatalous: haetaan ", nrow(todo), " raporttia")
    res <- vector("list", nrow(todo)); pool <- curl::new_pool(host_con = 6)
    for (i in seq_len(nrow(todo))) local({ i <- i
      curl::curl_fetch_multi(todo$tunnusluvut[i], pool = pool, handle = curl::new_handle(timeout = 180),
        done = function(r) if (r$status_code == 200) res[[i]] <<- r$content, fail = function(e) NULL) })
    curl::multi_run(pool = pool)
    nw <- lapply(seq_len(nrow(todo)), function(i) {
      if (is.null(res[[i]])) return(NULL)
      j <- tryCatch(fromJSON(rawToChar(res[[i]]), simplifyVector = TRUE), error = function(e) NULL)
      if (!is.data.frame(j) || !nrow(j)) return(NULL)
      v <- as.list(as.numeric(j$arvo[match(KT_CODES, j$tunnusluku)])); names(v) <- names(KT_CODES)
      data.frame(rk = todo$raportointikokonaisuus[i], ytunnus = todo$ytunnus[i], kausi = todo$raportointikausi[i],
                 hyv = todo$hyvaksymispvm[i], v, stringsAsFactors = FALSE) })
    ok <- !vapply(nw, is.null, TRUE)
    if (any(!ok)) CHECKS <<- c(CHECKS, sprintf("kuntatalous: %d raportin haku epaonnistui (esim. %s)", sum(!ok), todo$tunnusluvut[which(!ok)[1]]))
    if (any(ok)) { nw <- do.call(rbind, nw[ok]); kn <- paste(nw$rk, nw$ytunnus, nw$kausi)
      b <- rbind(b[!(kb %in% kn), ], nw[names(b)]) }
  }
  b <- b[paste(b$rk, b$ytunnus, b$kausi) %in% ka, ]       # poistetut raportit pois
  dir.create(CACHE_DIR, showWarnings = FALSE); write.csv(b[order(b$rk, b$kausi, b$ytunnus), ], cf, row.names = FALSE)
  .kt_memo$d <- b; b
}
fetch_kt <- function(s) {
  b <- kt_docs(); b <- b[b$rk == s$rk, ]
  nas <- sum(is.na(b$toimintakate) | is.na(b$vuosikate) | is.na(b$inv))
  if (nas) CHECKS <<- c(CHECKS, sprintf("%s: %d raportista puuttuu toimintakate, vuosikate tai investointimenot", s$id, nas))
  b[is.na(b)] <- 0
  v <- switch(s$item, toimintakate = b$toimintakate, vuosikate = b$vuosikate, inv = b$inv,
    # toiminnan ja investointien rahavirta rahoituslaskelman kaavalla (neljannesvuosiraportoinnissa ei rahoituslaskelmaa):
    # vuosikate + satunnaiset erat - pysyvien vastaavien luovutusvoitot + luovutustappiot (myos satunnaisissa erissa)
    # - investointimenot + rahoitusosuudet + luovutustulot. Muita tulorahoituksen korjaueria ei ole raportoinnissa.
    rahavirta = b$vuosikate + b$satunnaiset - b$luovutusvoitot + b$luovutustappiot - b$sat_luovutusvoitot + b$sat_luovutustappiot -
      b$inv + b$rahoitusosuudet + b$luovutustulot,
    stop(s$id, ": tuntematon item ", s$item))
  k <- sort(unique(b$kausi)); n <- as.numeric(table(b$kausi)[k]); x <- tapply(v, b$kausi, sum)[k]
  # koodien tarkistus: toimintakate = toimintatuotot - toimintakulut (+ valmistus omaan kayttoon ja varastojen muutos, pienia)
  e <- abs(tapply(b$tuotot - b$kulut - b$toimintakate, b$kausi, sum)[k]) / tapply(b$kulut, b$kausi, sum)[k]
  if (any(e > 0.03)) stop(s$id, ": toimintakate ei vastaa tuottojen ja kulujen erotusta kaudella ", paste(k[e > 0.03], collapse = ", "), " (tunnuslukukoodit muuttuneet?)")
  ok <- vapply(seq_along(k), function(i) i <= 4 || n[i] >= 0.95 * median(n[(i - 4):(i - 1)]), TRUE)
  if (any(!ok)) message("  ", s$id, ": keskeneraiset kaudet pois: ", paste(k[!ok], collapse = ", "))
  if (any(!ok[-length(ok)])) CHECKS <<- c(CHECKS, sprintf("%s: vajaa raportoijamaara kaudella %s", s$id, paste(head(k[!ok], -1), collapse = ", ")))
  data.frame(date = paste0(substr(k, 1, 4), "-", substr(k, 6, 7)), value = as.numeric(x) / 1e9)[ok, ]
}

# Fintraffic LAM (Digitraffic): raskaan liikenteen kuukausisummat asemittain. Taso ketjutetaan kuukausimuutoksista
# samoilta asemilta (asemien lisaykset eivat vaikuta), summat jaetaan painotetulla kalenteripaivien maaralla
# (ma-to 1,0, pe 0,93, la 0,26, su ja arkipyhat 0,23; estimoitu Uudenmaan paivadatasta 2025). Kuluva kuukausi pois.
LAM_API <- "https://tie.digitraffic.fi/api/tms/v1/history"
easter_date <- function(y) {
  a <- y %% 19; b <- y %/% 100; c <- y %% 100; d <- b %/% 4; e <- b %% 4; f <- (b + 8) %/% 25; g <- (b - f + 1) %/% 3
  h <- (19 * a + b - d - g + 15) %% 30; i <- c %/% 4; k <- c %% 4; l <- (32 + 2 * e + 2 * i - h - k) %% 7; m <- (a + 11 * h + 22 * l) %/% 451
  as.Date(sprintf("%d-%02d-%02d", y, (h + l - 7 * m + 114) %/% 31, ((h + l - 7 * m + 114) %% 31) + 1))
}
lam_days <- function(ym) {
  y <- as.integer(substr(ym, 1, 4)); d0 <- as.Date(paste0(ym, "-01")); d <- seq(d0, seq(d0, by = "month", length.out = 2)[2] - 1, by = "day")
  e <- easter_date(y); mid <- as.Date(sprintf("%d-06-%02d", y, 19:25)); mid <- mid[as.integer(format(mid, "%u")) == 5]
  hol <- c(as.Date(sprintf("%d-%s", y, c("01-01", "01-06", "05-01", "12-06", "12-24", "12-25", "12-26"))), e - 2, e + 1, e + 39, mid, mid + 1)
  w <- c(1.01, 1.022, 1.025, 1.015, 0.927, 0.262, 0.226)[as.integer(format(d, "%u"))]
  sum(ifelse(d %in% hol, 0.226, w))
}
fetch_lam <- function(s) {
  last <- format(seq(as.Date(format(Sys.Date(), "%Y-%m-01")), by = "-1 month", length.out = 2)[2], "%Y-%m")
  x <- do.call(rbind, lapply(s$sets, function(p) {
    u <- paste0(LAM_API, "?api=liikennemaara&tyyppi=kk&pvm=", s$from, "&loppu=", last, "&lam_type=option2&pistejoukko=", p,
                "&ryhma=", URLencode(s$group_code, reserved = TRUE), "&suunta=&sisallytakaistat=0")
    r <- RETRY("GET", u, timeout(600), add_headers(`Digitraffic-User` = "suhdannetilanne.fi"), times = 3, pause_base = 5, quiet = TRUE)
    stop_for_status(r)
    y <- read.csv(text = content(r, "text", encoding = "UTF-8"), sep = ";", colClasses = "character", check.names = FALSE)
    data.frame(st = y[[1]], date = paste0(y$vuosi, "-", y$kuukausi), v = suppressWarnings(as.numeric(y[[ncol(y)]])))
  }))
  x <- x[!is.na(x$v) & x$v > 0 & x$date <= last, ]; x <- x[!duplicated(x[c("st", "date")]), ]
  ms <- sort(unique(x$date)); x$a <- x$v / vapply(ms, lam_days, 0)[match(x$date, ms)]
  w <- lapply(split(x, x$date), function(z) setNames(z$a, z$st))
  lev <- numeric(length(ms)); lev[1] <- 100
  for (i in seq_along(ms)[-1]) {
    a <- w[[ms[i]]]; b <- w[[ms[i - 1]]]; k <- intersect(names(a), names(b))
    k <- k[abs(log(a[k] / b[k])) < 0.4]            # mittauskatkot pois
    lev[i] <- lev[i - 1] * sum(a[k]) / sum(b[k])
  }
  data.frame(date = ms, value = lev)
}

# Digitraffic, rautatiet: ajettujen (ei peruttujen) tavarajunien maara paivittain, kuukauden paivakeskiarvo.
# Historia repossa (data/tavarajunat.csv), uudet paivat haetaan GraphQL-rajapinnasta ja talletetaan valimuistiin.
RAIL_API <- "https://rata.digitraffic.fi/api/v2/graphql/graphql"
rail_day <- function(d) {
  q <- sprintf('{ trainsByDepartureDate(departureDate: "%s", where: {trainType: {trainCategory: {name: {equals: "Cargo"}}}}) { cancelled } }', d)
  r <- RETRY("POST", RAIL_API, body = toJSON(list(query = q), auto_unbox = TRUE), content_type_json(), timeout(60),
             add_headers(`Digitraffic-User` = "suhdannetilanne.fi"), times = 3, pause_base = 3, quiet = TRUE)
  stop_for_status(r)
  x <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)$data$trainsByDepartureDate
  c(ajetut = sum(!vapply(x, function(t) isTRUE(t$cancelled), TRUE)), kaikki = length(x))
}
fetch_rail <- function(s) {
  b <- read.csv(s$file, colClasses = c("character", "numeric", "numeric"))
  cf <- file.path(CACHE_DIR, "tavarajunat_paivat.csv")
  if (file.exists(cf)) { c2 <- read.csv(cf, colClasses = c("character", "numeric", "numeric")); b <- rbind(b[!b$pvm %in% c2$pvm, ], c2) }
  end <- Sys.Date() - 2                                   # perumistiedot tarkentuvat; viimeiset paivat haetaan uudelleen
  from <- max(as.Date(max(b$pvm)) - 3, as.Date("2015-12-01"))
  for (d in if (from <= end) as.character(seq(from, end, by = "day")) else character()) {
    v <- tryCatch(rail_day(d), error = function(e) NULL)
    if (!is.null(v)) b <- rbind(b[b$pvm != d, ], data.frame(pvm = d, ajetut = v[["ajetut"]], kaikki = v[["kaikki"]]))
  }
  b <- b[order(b$pvm), ]; dir.create(CACHE_DIR, showWarnings = FALSE); write.csv(b, cf, row.names = FALSE)
  b$kk <- substr(b$pvm, 1, 7)
  n <- tapply(b$pvm, b$kk, length); m <- tapply(b$ajetut, b$kk, mean)
  dim <- vapply(names(n), function(k) { d0 <- as.Date(paste0(k, "-01")); as.integer(format(seq(d0, by = "month", length.out = 2)[2] - 1, "%d")) }, 0L)
  ok <- n == dim & names(n) >= s$from                     # vain taydet kuukaudet
  data.frame(date = names(n)[ok], value = as.numeric(m[ok]))
}

# Google Trends: hakusanojen kuukausittainen hakuindeksi Suomesta (0-100; samassa kyselyssa haetuilla sanoilla yhteinen skaala).
# Useampi hakusana summataan (esim. YT- ja muutosneuvottelut, nimi vaihtui 2022). Kesken oleva kuukausi jatetaan pois.
# Google rajoittaa kyselyja: epaonnistuessa kaytetaan valimuistia (fetch_series) tai sen puuttuessa repon pohja-aineistoa (s$file).
gt_fetch <- function(s) {
  GT <- "https://trends.google.com/trends/"; h <- handle("https://trends.google.com")
  GET("https://trends.google.com/?geo=FI", handle = h, timeout(30))            # evaste ennen rajapintakutsuja
  tf <- paste(if (is.null(s$alku)) "2004-01-01" else s$alku, format(Sys.Date(), "%Y-%m-%d"))
  req <- list(comparisonItem = lapply(s$hakusanat, function(k) list(keyword = k, geo = "FI", time = tf)), category = 0, property = "")
  js1 <- function(r) { stop_for_status(r); fromJSON(sub("^[^{]*", "", content(r, "text", encoding = "UTF-8")), simplifyVector = FALSE) }
  ex <- js1(GET(paste0(GT, "api/explore"), handle = h, timeout(30), query = list(hl = "fi", tz = "-120", req = toJSON(req, auto_unbox = TRUE))))
  w <- Filter(function(x) identical(x$id, "TIMESERIES"), ex$widgets)[[1]]
  js <- js1(GET(paste0(GT, "api/widgetdata/multiline"), handle = h, timeout(30),
                query = list(hl = "fi", tz = "-120", req = toJSON(w$request, auto_unbox = TRUE, null = "null"), token = w$token)))
  tl <- Filter(function(p) !isTRUE(p$isPartial), js$default$timelineData)
  if (length(tl) < 60) stop("liian lyhyt sarja")
  data.frame(date = vapply(tl, function(p) format(as.POSIXct(as.numeric(p$time), origin = "1970-01-01", tz = "UTC"), "%Y-%m"), ""),
             value = vapply(tl, function(p) sum(unlist(p$value)), 0))
}
# korit: useampi hakusanaryhma yhdeksi indeksiksi. Eri kyselyiden skaalat eivat ole vertailukelpoisia, joten kukin kori
# standardoidaan (keskiarvo 0, keskihajonta 1) ja korien keskiarvo otetaan kuukausittain saatavilla olevista.
gt_korit <- function(s) {
  ps <- lapply(seq_along(s$korit), function(i) { if (i > 1) Sys.sleep(2); x <- gt_fetch(s$korit[[i]])
    data.frame(date = x$date, z = (x$value - mean(x$value)) / sd(x$value)) })
  d <- sort(unique(unlist(lapply(ps, `[[`, "date"))))
  m <- sapply(ps, function(x) x$z[match(d, x$date)])
  data.frame(date = d, value = round(rowMeans(m, na.rm = TRUE), 4))
}
fetch_gtrends <- function(s) tryCatch(if (is.null(s$korit)) gt_fetch(s) else gt_korit(s), error = function(e) {
  if (file.exists(file.path(CACHE_DIR, paste0(s$id, ".csv")))) stop(e)
  message("  VAROITUS ", s$id, ": Google Trends ei vastannut, kaytetaan pohja-aineistoa ", s$file, " (", conditionMessage(e), ")")
  STALE <<- c(STALE, s$id); structure(read.csv(s$file, colClasses = c("character", "numeric")), seed = TRUE) })   # seed: ei valimuistiin

# Euroopan komission AMECO (Redisstat): vuosisarja, esim. NAWRU (rakenteellinen tyottomyys), mukana ennustevuodet
AMECO_API <- "https://webgate.ec.europa.eu/ecfin/redisstat/api/dissemination/statistics/1.0/data/"
fetch_ameco <- function(s) {
  x <- fromJSON(get_text(paste0(AMECO_API, s$ds, "?lang=EN&ref_area=", if (is.null(s$geo)) "FIN" else s$geo, "&item=", s$item)), simplifyVector = FALSE)
  tp <- names(x$dimension$TIME_PERIOD$category$index); ix <- unlist(x$dimension$TIME_PERIOD$category$index)
  v <- vapply(seq_along(tp), function(j) { z <- x$value[[as.character(ix[j])]]; if (is.null(z)) NA_real_ else as.numeric(z) }, 0)
  d <- data.frame(date = tp, value = v); d <- d[!is.na(d$value), ]; d[order(d$date), ]
}
# vertailutaso trendin tilalle (bench): vuosiarvot vuoden puolivaliin ja lineaarinen interpolointi kuukausille
bench_path <- function(s, dates) {
  b <- fetch_series(c(s$bench, list(id = paste0(s$id, "__bench"))))
  approx(as.numeric(b$date) + 0.5, b$value, xout = as.integer(substr(dates, 1, 4)) + (as.integer(substr(dates, 6, 7)) - 0.5) / 12, rule = 2)$y
}

# summa useasta sarjasta (esim. sosiaaliturvarahastot = tyoelakelaitokset + muut; nettovelka = velat - varat)
fetch_sum <- function(s) {
  ds <- lapply(seq_along(s$parts), function(j) { d <- fetch_series(c(s$parts[[j]], list(id = paste0(s$id, "_p", j))))
    if (isTRUE(s$parts[[j]]$neg)) d$value <- -d$value; d })                    # neg: vahennettava osa (esim. varat nettovelassa)
  Reduce(function(a, b) { m <- merge(a, b, by = "date"); data.frame(date = m$date, value = m$value.x + m$value.y) }, ds)
}

# julkisyhteisojen velkasuhteen muutoksen hajotelma (4 nelj. liukuvat summat, muutos vuodentakaisesta, %-yks.):
# d = D / Y, dd = d_t - d_t-4 = -(B9 + INT) / Y + INT / Y - g / (1 + g) * d_t-4 + muut
# D = EDP-velka (sulautettu), Y = nimellinen BKT, B9 = rahoitusjaama, INT = korkomenot (pl. julkisyhteisojen valiset)
.dd_memo <- new.env()
fetch_jt_decomp <- function(s) {
  if (is.null(.dd_memo$x)) {
    g <- function(id, tb, pick) fetch_series(list(id = id, source = "statfin", table = tb, pick = pick))
    jt <- function(code) list(taloustoimi_1_20180101 = code, sektoriluokitus_7_20230101 = "S13", contentscode = "jtume-TASM")
    D <- g("jt_dd_velka", "jyev/11yv.px", list(sektoriluokitus_7_20230101 = "S13_C", varojenluokitus_5_20180101 = "F2TF4", contentscode = "jyev-K"))
    Y <- g("jt_dd_bkt", "ntp/132h.px", list(taloustoimi_1_20180101 = "B1GMH", contentscode = "tasmcp"))
    B <- g("jt_dd_b9", "jtume/11zf.px", jt("B9")); I1 <- g("jt_dd_d41", "jtume/11zf.px", jt("D41K")); I2 <- g("jt_dd_d41s13", "jtume/11zf.px", jt("D411KS13"))
    q <- sort(Reduce(intersect, list(D$date, Y$date, B$date, I1$date, I2$date)))
    v <- function(d) d$value[match(q, d$date)]; r4 <- function(x) as.numeric(stats::filter(x, rep(1, 4), sides = 1)); L4 <- function(x) c(rep(NA, 4), head(x, -4))
    Dv <- v(D); Y4 <- r4(v(Y)); B4 <- r4(v(B)); I4 <- r4(v(I1) - v(I2))
    d <- 100 * Dv / Y4; gr <- Y4 / L4(Y4) - 1
    x <- data.frame(date = q, ratio = d, dd = d - L4(d), pb = -100 * (B4 + I4) / Y4, int = 100 * I4 / Y4, growth = -gr / (1 + gr) * L4(d), irate = 100 * I4 / L4(Dv), ngr = 100 * gr)
    x$rg <- x$irate - x$ngr                     # korko-kasvuero r - g
    x$sfa <- x$dd - x$pb - x$int - x$growth   # virta-varantokorjaus
    .dd_memo$x <- x }
  x <- .dd_memo$x; data.frame(date = x$date, value = x[[s$part]])
}

# julkisten kulutusmenojen (P3, S13, kayvin hinnoin) vuosimuutoksen hajotelma menolajeittain, 4 nelj. liukuvat summat, %-yks.:
# P3 = palkansaajakorvaukset + valituotekaytto + kiinteän paaoman kuluminen + ostopalvelut (D632) - myyntitulot (P11 + P131 + P12) + muut (tuotantoverot ym.)
.jk_memo <- new.env()
fetch_jk_decomp <- function(s) {
  if (is.null(.jk_memo$x)) {
    g <- function(code) fetch_series(list(id = paste0("jk_", code), source = "statfin", table = "jtume/11zf.px",
                                          pick = list(taloustoimi_1_20180101 = code, sektoriluokitus_7_20230101 = "S13", contentscode = "jtume-TASM")))
    codes <- c("P3K", "D1K", "P2K", "P51CR", "D632K", "P11R", "P131R", "P12R"); X <- lapply(codes, g); names(X) <- codes
    q <- sort(Reduce(intersect, lapply(X, function(d) d$date)))
    r4 <- function(x) as.numeric(stats::filter(x, rep(1, 4), sides = 1)); L4 <- function(x) c(rep(NA, 4), head(x, -4))
    v <- lapply(X, function(d) r4(d$value[match(q, d$date)]))
    T0 <- L4(v$P3K); ct <- function(x) 100 * (x - L4(x)) / T0
    x <- data.frame(date = q, tot = 100 * (v$P3K / T0 - 1), d1 = ct(v$D1K), p2 = ct(v$P2K), p51c = ct(v$P51CR), d632 = ct(v$D632K),
                    sales = -ct(v$P11R + v$P131R + v$P12R))
    x$muu <- x$tot - x$d1 - x$p2 - x$p51c - x$d632 - x$sales
    .jk_memo$x <- x }
  x <- .jk_memo$x; data.frame(date = x$date, value = x[[s$part]])
}

# tyoelakelaitosten (S13141) sijoitustuoton arvio neljannesvuosittain, % edellisen neljanneksen rahoitusvaroista:
# arvonmuutokset = varojen muutos - rahoitustaloustoimet (sis. muut volyymimuutokset), omaisuustulot = D.4 tuloina (korot, osingot ym.)
# julkaistaan neljan neljanneksen summina; ei ole sama kuin Telan julkaisema tuotto (kattavuus, arvostus, rahavirtojen painotus)
.tel_memo <- new.env()
fetch_tel_ret <- function(s) {
  if (is.null(.tel_memo$x)) {
    g <- function(id, tb, pick) fetch_series(list(id = id, source = "statfin", table = tb, pick = pick))
    rp <- function(cc) list(varojenluokitus_5_20180101 = "F0", `sektoriluokitus_7_20230101-rtp-sektori` = "S13141",
                            `sektoriluokitus_7_20230101-vastinsektori` = "S0", contentscode = cc)
    A <- g("tel_varat", "rtp/11n9.px", rp("rtp-K")); Tr <- g("tel_tt", "rtp/11n9.px", rp("V"))
    D4 <- g("tel_d4", "jtume/11zf.px", list(taloustoimi_1_20180101 = "D4RU", sektoriluokitus_7_20230101 = "S13141", contentscode = "jtume-TASM"))
    q <- sort(Reduce(intersect, list(A$date, Tr$date, D4$date)))
    v <- function(d) d$value[match(q, d$date)]; L1 <- function(x) c(NA, head(x, -1)); r4 <- function(x) as.numeric(stats::filter(x, rep(1, 4), sides = 1))
    a <- v(A); hg <- 100 * (a - L1(a) - v(Tr)) / L1(a); inc <- 100 * v(D4) / L1(a)
    .tel_memo$x <- data.frame(date = q, hg = r4(hg), inc = r4(inc), ret = r4(hg + inc)) }
  x <- .tel_memo$x; data.frame(date = x$date, value = x[[s$part]])
}

fetch_series <- function(s) {
  f <- switch(s$source, statfin = fetch_statfin, splice = fetch_splice, eurostat = fetch_eurostat, hicp_ctrb = fetch_hicp_ctrb, ntp_ctrb = fetch_ntp_ctrb, hhi_ctrb = fetch_hhi_ctrb, khi_ctrb = fetch_khi_ctrb, xlsx = fetch_xlsx, stoxx = fetch_stoxx, lam = fetch_lam, rail = fetch_rail, gtrends = fetch_gtrends, ameco = fetch_ameco, vk = fetch_vk, kt = fetch_kt, sum = fetch_sum, jt_decomp = fetch_jt_decomp, jk_decomp = fetch_jk_decomp, tel_ret = fetch_tel_ret, gdp_np = fetch_gdp_np,
              ecb = fetch_ecb, fred = fetch_fred, bof = fetch_bof, wb = fetch_wb, stop("Tuntematon lahde ", s$source))
  # valimuisti: onnistunut haku tallennetaan, epaonnistuessa kaytetaan edellista hakua
  cache <- file.path(CACHE_DIR, paste0(s$id, ".csv"))
  # Google Trends: kuukausidata, ja tiheat haut johtavat estoon (HTTP 429). Haetaan vain, jos tallenne on yli GT_MAX_D paivaa
  # vanha tai siita puuttuu paattynyt kuukausi.
  # LAM (Digitraffic): kuukausidata, jokainen haku kestaa palvelimella ~20 s (10 hakua = noin 3 min joka ajossa). Sama saanto,
  # lisaksi tallenne kelpaa vasta, kun se on haettu aikaisintaan kuun LAM_SETTLE_D. paivana (edellisen kuun luvut asettuneet).
  if (s$source %in% c("gtrends", "lam") && file.exists(cache) && file.exists(paste0(cache, ".t")) && !identical(Sys.getenv("PX_FULL"), "1")) {
    x <- read.csv(cache, colClasses = c("character", "numeric")); t0 <- as.POSIXct(readLines(paste0(cache, ".t"))[1])
    pm <- format(seq(as.Date(format(Sys.Date(), "%Y-%m-01")), by = "-1 month", length.out = 2)[2], "%Y-%m")
    settled <- !identical(s$source, "lam") || as.Date(t0) >= as.Date(format(Sys.Date(), "%Y-%m-01")) + LAM_SETTLE_D - 1
    if (difftime(Sys.time(), t0, units = "days") < GT_MAX_D && max(x$date) >= pm && settled) { message("  ", s$id, ": tallenne ", format(t0, "%d.%m.%Y"), ", ei uutta hakua"); gt_ok <- x } }
  d <- if (exists("gt_ok", inherits = FALSE)) gt_ok else tryCatch({
    x <- f(s); if (isTRUE(s$na0)) x$value[is.na(x$value)] <- 0   # na0: puuttuva = ei kuljetuksia (esim. "." meriliikenteen tavaralajeissa)
    dir.create(CACHE_DIR, showWarnings = FALSE)
    if (!isTRUE(attr(x, "seed"))) { write.csv(x, cache, row.names = FALSE); writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), paste0(cache, ".t")) }; x
  }, error = function(e) {
    if (!file.exists(cache)) stop("Haku epaonnistui eika valimuistia ole: ", s$id, " (", conditionMessage(e), ")")
    # valimuistin ika haun aikaleimasta (tiedoston mtime voi muuttua valimuistin palautuksessa)
    t0 <- if (file.exists(paste0(cache, ".t"))) as.POSIXct(readLines(paste0(cache, ".t"))[1]) else file.mtime(cache)
    message("  VAROITUS ", s$id, ": lahde ei vastannut, kaytetaan valimuistia (", format(t0, "%d.%m.%Y"), "): ", conditionMessage(e))
    STALE <<- c(STALE, s$id)
    if (difftime(Sys.time(), t0, units = "days") > STALE_DAYS) STALE_OLD <<- c(STALE_OLD, s$id)
    read.csv(cache, colClasses = c("character", "numeric"))
  })
  if (isTRUE(s$ytd12)) {                           # kumulatiivinen vuoden alusta -> 12 kk liukuva summa: x_m + x_joulu(v-1) - x_m(v-1)
    d <- d[order(d$date), ]; y <- substr(d$date, 1, 4); mo <- substr(d$date, 6, 7)
    dec <- d$value[match(paste0(as.integer(y) - 1, "-12"), d$date)]; prev <- d$value[match(paste0(as.integer(y) - 1, "-", mo), d$date)]
    d$value <- ifelse(mo == "12", d$value, d$value + dec - prev) }
  if (isTRUE(s$sahm)) {                            # Sahmin saanto: 3 kk keskiarvo miinus sen minimi edeltavalta 12 kk:lta (%-yks.)
    d <- d[order(d$date), ]; m3 <- as.numeric(stats::filter(d$value, rep(1 / 3, 3), sides = 1))
    mn <- vapply(seq_along(m3), function(i) if (i <= 12) NA_real_ else suppressWarnings(min(m3[(i - 12):(i - 1)], na.rm = TRUE)), 0)
    d$value <- m3 - ifelse(is.finite(mn), mn, NA) }
  if (isTRUE(s$to_quarter) || identical(s$to_quarter, "sum") || identical(s$to_quarter, "last")) {   # kuukausisarja -> neljannes (keskiarvo tai "sum"), vain taydet neljannekset
    q <- sprintf("%s-Q%d", substr(d$date, 1, 4), (as.integer(substr(d$date, 6, 7)) - 1) %/% 3 + 1)
    agg <- if (identical(s$to_quarter, "sum")) sum else if (identical(s$to_quarter, "last")) function(v) v[3] else mean
    a <- tapply(d$value, q, function(v) if (sum(!is.na(v)) == 3) agg(v) else NA)
    d <- data.frame(date = names(a), value = as.numeric(a))
  }
  if (isTRUE(s$q_interp)) {                       # neljannesvuosikysely kuukausittaiseksi: arvo kyselykuukaudelle
    d <- d[!is.na(d$value), ]                       # (neljanneksen 1. kk), valikuukaudet lineaarisesti
    q <- as.integer(substr(d$date, nchar(d$date), nchar(d$date)))
    mi <- as.integer(substr(d$date, 1, 4)) * 12 + 3 * (q - 1)
    full <- min(mi):max(mi)
    d <- data.frame(date = sprintf("%d-%02d", full %/% 12, full %% 12 + 1), value = approx(mi, d$value, full)$y)
  }
  if (!is.null(s$shift_q)) {                       # neljannesten siirto (esim. luotonantokysely: kierros koskee edellista neljannesta)
    qi <- as.integer(substr(d$date, 1, 4)) * 4 + as.integer(substr(d$date, 7, 7)) - 1 + s$shift_q
    d$date <- sprintf("%d-Q%d", qi %/% 4, qi %% 4 + 1) }
  if (!is.null(s$ma)) {                            # liukuva keskiarvo (jakson omassa frekvenssissa, ennen kuukausinakymaan siirtoa)
    d <- d[order(d$date), ]; d$value <- as.numeric(stats::filter(d$value, rep(1 / s$ma, s$ma), sides = 1)) }
  if (isTRUE(s$q_to_m)) {                         # neljannesvuosisarja kuukausinakymaan: neljanneksen viimeinen kuukausi
    d$date <- sprintf("%s-%02d", substr(d$date, 1, 4), 3 * as.integer(substr(d$date, 7, 7)))
  }
  if (!is.null(s$roll)) {                          # liukuva summa (esim. 12 kk konkurssit), vain taydet ikkunat
    d <- d[order(d$date), ]; d$value <- as.numeric(stats::filter(d$value, rep(1, s$roll), sides = 1))
  }
  if (isTRUE(s$stl)) {                             # kausitasoitus stl:lla (alkuperainen sarja, ei julkaistua kausitasoitettua)
    d <- d[order(d$date), ]; ok <- which(!is.na(d$value)); d <- d[min(ok):max(ok), ]
    f <- if (grepl("-Q", d$date[1])) 4 else 12
    st <- c(as.integer(substr(d$date[1], 1, 4)), if (f == 4) as.integer(substr(d$date[1], 7, 7)) else as.integer(substr(d$date[1], 6, 7)))
    x <- approx(seq_along(d$value), d$value, seq_along(d$value))$y
    fit <- stl(ts(x, start = st, frequency = f), s.window = "periodic", robust = TRUE)
    d$value <- x - as.numeric(fit$time.series[, "seasonal"]) }
  if (!is.null(s$div)) {                           # suhde toiseen sarjaan: div_mult * x / y (esim. % BKT:stä, deflaattori, tuottavuus)
    dv <- if (!is.null(s$div$source)) list(s$div) else s$div   # useampi jakaja peräkkäin (esim. vaihtosuhde)
    for (j in seq_along(dv)) {
      e <- fetch_series(c(dv[[j]], list(id = paste0(s$id, "_div", j))))
      m <- merge(d, e, by = "date"); d <- data.frame(date = m$date, value = m$value.x / m$value.y) }
    d$value <- d$value * (if (is.null(s$div_mult)) 100 else s$div_mult) }
  if (!is.null(s$vac_emp)) {                       # avoimien tyopaikkojen aste: V / (V + tyolliset) * 100
    e <- fetch_series(c(s$vac_emp, list(id = paste0(s$id, "_emp"))))
    m <- merge(d, e, by = "date")
    d <- data.frame(date = m$date, value = 100 * m$value.x / (m$value.x + m$value.y)) }
  if (!is.null(s$per)) {                           # suhde toiseen sarjaan (esim. avoimet tyopaikat / tyottomat)
    e <- fetch_series(c(s$per, list(id = paste0(s$id, "_per"))))
    m <- merge(d, e, by = "date")
    d <- data.frame(date = m$date, value = m$value.x / m$value.y) }
  if (!is.null(s$mult)) d$value <- d$value * s$mult  # yksikonmuunnos (esim. milj. -> mrd. euroa)
  if (!is.null(s$contrib_of)) {                     # vaikutus kokonaisen muutokseen, %-yks.: 100 * (X_t - X_t-L) / T_t-L (osat summautuvat kokonaisen muutokseen)
    e <- fetch_series(c(s$contrib_of, list(id = paste0(s$id, "_tot"))))
    m <- merge(d, e, by = "date"); m <- m[order(m$date), ]; n <- nrow(m); L <- if (is.null(s$contrib_lag)) 12 else s$contrib_lag
    d <- data.frame(date = m$date, value = c(rep(NA, L), 100 * (m$value.x[(L + 1):n] - m$value.x[1:(n - L)]) / m$value.y[1:(n - L)])) }
  if (!is.null(s$pct_lag)) {                        # muutos %, edellisesta vuodesta (lag 4 nelj. / 12 kk)
    d <- d[order(d$date), ]; n <- nrow(d); L <- s$pct_lag
    d$value <- c(rep(NA, L), 100 * (d$value[(L + 1):n] / d$value[1:(n - L)] - 1)) }
  if (!is.null(s$rebase)) {                         # perusvuosi = 100 (vuoden havaintojen keskiarvo)
    b <- mean(d$value[substr(d$date, 1, 4) == as.character(s$rebase)], na.rm = TRUE)
    if (!is.finite(b)) stop(s$id, ": perusvuodelta ", s$rebase, " ei havaintoja")
    d$value <- 100 * d$value / b }
  if (!is.null(s$deflate)) {                       # nimellinen sarja -> reaalinen (hintaindeksilla)
    p <- fetch_series(c(s$deflate, list(id = paste0(s$id, "_defl"))))
    m <- merge(d, p, by = "date")
    d <- data.frame(date = m$date, value = m$value.x / m$value.y * 100)
  }
  d <- d[order(d$date), ]
  if (isTRUE(s$daily)) return(d[!is.na(d$value), ])   # paivadata: pyhapaivat pois, ei interpolointia
  # pois alku- ja loppupaan puuttuvat, sisalla interpoloidaan
  ok <- which(!is.na(d$value))
  d <- d[min(ok):max(ok), ]
  if (anyNA(d$value)) {
    message("  HUOM ", s$id, ": ", sum(is.na(d$value)), " puuttuvaa interpoloitu"); INTERP[[s$id]] <<- d$date[is.na(d$value)]
    d$value <- approx(seq_along(d$value), d$value, seq_along(d$value))$y
  }
  if (!is.null(s$blank)) d$value[d$date >= s$blank[[1]] & d$date <= s$blank[[2]]] <- NA   # sarjakatko: jakso tyhjaksi (esim. sote-siirto), kuviossa aukko
  d
}

# ---------------------------------------------------------------------
# Esikasittely: trend (valmis), none, sa_trend (stl)
# ---------------------------------------------------------------------
preprocess <- function(d, handling, freq) {
  if (handling %in% c("trend", "none")) return(d)
  if (handling == "sa") {                          # kausitasoitus: stl:n kausikomponentti pois, satunnaisvaihtelu jaa
    f <- if (freq == "M") 12 else 4
    st <- c(as.integer(substr(d$date[1], 1, 4)), per_idx(d$date[1], freq) %% f + 1)
    fit <- stl(ts(d$value, start = st, frequency = f), s.window = "periodic", robust = TRUE)
    d$value <- d$value - as.numeric(fit$time.series[, "seasonal"]); return(d)
  }
  if (handling == "sa_trend") {
    f <- if (freq == "M") 12 else 4
    st <- c(as.integer(substr(d$date[1], 1, 4)), per_idx(d$date[1], freq) %% f + 1)
    fit <- stl(ts(d$value, start = st, frequency = f), s.window = "periodic", robust = TRUE)
    d$value <- as.numeric(fit$time.series[, "trend"]); return(d)
  }
  stop("Tuntematon handling ", handling)
}

# ---------------------------------------------------------------------
# Kello: taso = standardoitu HP-poikkeama, muutos = tason muutos skaalattuna
# ---------------------------------------------------------------------
hp_trend <- function(y, lambda) {
  n <- length(y); D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}

# jatketaan sarjaa AR-ennusteella: volyymit erotuksista (kasvuvauhti jatkuu), muut tasoista (palautuu keskiarvoon)
ext_ar <- function(y, h, freq, kind) {
  om <- if (freq == "M") 12 else 4
  if (kind == "volume") { f <- ar(diff(y), order.max = om, aic = TRUE, method = "yule-walker")
    return(c(y, y[length(y)] + cumsum(as.numeric(predict(f, n.ahead = h)$pred)))) }
  f <- ar(y, order.max = om, aic = TRUE, method = "yule-walker")
  c(y, as.numeric(predict(f, n.ahead = h)$pred))
}

clock_series <- function(d, s, freq) {
  y <- if (s$kind == "volume") 100 * log(d$value) else d$value
  n <- length(y); ye <- ext_ar(y, EXT_H[[freq]], freq, s$kind)
  lam <- if (is.null(s$lambda)) LAMBDA[[freq]] else s$lambda          # tyomarkkina-asteille jaykempi trendi
  sm <- if (isTRUE(s$nosmooth)) y else hp_trend(ye, LAMBDA_S[[freq]])[1:n]   # kohinasuodin (ei valmiille trendisarjoille)
  # volume/balance: poikkeama pitkan aikavalin trendista (HP-kaistanpaasto)
  # level (korot, stressi, epavarmuus): taso suhteessa omaan historiaan, ei trendia
  tr  <- if (s$kind == "level") rep(NA_real_, n) else if (!is.null(s$bench)) bench_path(s, d$date) else hp_trend(ye, lam)[1:n]   # bench: esim. NAWRU
  gap <- if (s$kind == "level") sm else sm - tr
  keep <- as.integer(substr(d$date, 1, 4)) >= Z_FROM
  lvl <- (gap - mean(gap[keep])) / sd(gap[keep])
  if (isTRUE(s$invert)) lvl <- -lvl
  # muutos: volyymeilla poikkeaman muutos; saldoluvuilla ja asteilla (ei kasvutrendia) tasoitetun sarjan oma muutos,
  # jotta trendin liike ei nay muutoksena (paikallaan pysyva aste = nollamuutos)
  kl  <- if (is.null(s$dlag)) 1 else s$dlag                     # dlag: muutos k kuukauden keskiarvona (pyoristetyt trendisarjat)
  dl  <- if (s$kind == "balance") (if (isTRUE(s$invert)) -1 else 1) * c(rep(NA, kl), diff(sm, lag = kl)) / kl else c(NA, diff(lvl))
  chg <- dl / sd(dl[keep], na.rm = TRUE)          # ei keskistysta: etumerkki sailyy
  # trendi sarjan omassa yksikossa (volyymit log-muodosta takaisin), naytetaan julkaistun arvon kuvassa
  trend <- if (s$kind == "volume") exp(tr / 100) else tr
  data.frame(date = d$date, level = lvl, change = chg, raw = d$value, trend = trend)
}

# ---------------------------------------------------------------------
# Aja
# ---------------------------------------------------------------------
cfg  <- fromJSON(CFG_PATH, simplifyVector = FALSE)
r3   <- function(x) ifelse(is.na(x), NA, round(x, 3))

TABLE_START <- format(Sys.Date() - 430, "%Y-%m-%d")    # paivasarjoista haetaan vain runsas vuosi
ECB_URLS <- file.path(CACHE_DIR, "ecb_urls.txt")
if (file.exists(ECB_URLS) && .Platform$OS.type == "unix") local({
  # edellisen ajon osoitteet tamanpaivaisiksi: paivakohtainen alkupaiva on TABLE_START, joka siirtyy joka paiva
  u <- sub("format=csvdata(&detail=dataonly)?", "format=csvdata&detail=dataonly", readLines(ECB_URLS))
  u <- unique(sub("startPeriod=\\d{4}-\\d{2}-\\d{2}$", paste0("startPeriod=", TABLE_START), u)); t0 <- Sys.time()
  hae <- function(v) parallel::mclapply(v, function(x) tryCatch(get_text_net(x), error = function(e) NULL), mc.cores = 4, mc.preschedule = FALSE)
  N <- ecb_niput(u); r <- hae(vapply(N, function(n) n$url, ""))
  for (k in seq_along(N)) if (is.character(r[[k]])) { z <- ecb_pura(r[[k]], N[[k]]); for (x in names(z)) assign(x, z[[x]], envir = ECB_PRE) }
  left <- setdiff(u, ls(ECB_PRE)); r <- hae(left)                    # puuttuvat yksitellen
  for (k in seq_along(left)) if (is.character(r[[k]])) assign(left[k], r[[k]], envir = ECB_PRE)
  message(sprintf("EKP: %d/%d sarjaa rinnakkain, %d kyselya, %.0f s", length(ls(ECB_PRE)), length(u), length(N) + length(left), as.numeric(difftime(Sys.time(), t0, units = "secs")))) })
sets_out <- list()
# ---------------------------------------------------------------------
# Tilannetaulukko: viimeisin arvo ja muutos 1 pv, 1 vk ja vuoden alusta
# chg: "kp" (korot, korkopisteina), "pct" (kurssit ja hinnat, %), "abs" (indeksit)
# kuukausisarjoille vain muutos vuoden alusta (edellisen vuoden joulukuusta)
# ---------------------------------------------------------------------
# valinnaiset sarjat (optional): jos lahde ei vastaa eika valimuistia ole, sarja jatetaan pois (kuvio piirretaan ilman sita)
for (k in rev(seq_along(cfg$series))) { s <- cfg$series[[k]]
  if (isTRUE(s$optional) && !isFALSE(s$enabled) && !file.exists(file.path(CACHE_DIR, paste0(s$id, ".csv")))) {
    ok <- tryCatch({ fetch_series(s); TRUE }, error = function(e) { message("  VAROITUS ", s$id, " ohitetaan: ", conditionMessage(e)); FALSE })
    if (!ok) { cfg$series[[k]] <- NULL; CHECKS <- c(CHECKS, paste("valinnainen sarja puuttuu:", s$id)) } } }
ser_cfg <- function(id) { x <- Filter(function(s) identical(s$id, id), cfg$series); if (!length(x)) stop("Sarjaa ei loydy: ", id); x[[1]] }
.tbl_memo <- new.env()
get_any <- function(id, raws) {
  if (!is.null(raws[[id]])) return(raws[[id]])
  if (!is.null(.tbl_memo[[id]])) return(.tbl_memo[[id]])
  .tbl_memo[[id]] <- get_any_(id, raws); .tbl_memo[[id]]
}
get_any_ <- function(id, raws) {
  s <- ser_cfg(id)
  if (identical(s$source, "spread")) { a <- get_any(s$a, raws); b <- get_any(s$b, raws); m <- merge(a, b, by = "date")
    return(data.frame(date = m$date, value = m$value.x - m$value.y)) }
  message("  taulukko ", id); fetch_series(s)
}
snap_row <- function(id, raws) {
  s <- ser_cfg(id); d <- get_any(id, raws); d <- d[!is.na(d$value), ]; d <- d[order(d$date), ]
  n <- nrow(d); last <- d$value[n]; ld <- d$date[n]; daily <- nchar(ld) == 10
  chg <- if (is.null(s$chg)) "abs" else s$chg
  dif <- function(ref) if (!length(ref) || is.na(ref)) NULL else switch(chg, kp = 100 * (last - ref), pct = 100 * (last / ref - 1), last - ref)
  at_or_before <- function(k) if (length(k)) d$value[max(k)] else NA
  ytd_ref <- at_or_before(which(substr(d$date, 1, 4) < substr(ld, 1, 4)))
  d1 <- if (daily && n > 1) dif(d$value[n - 1]) else NULL
  w1 <- if (daily) dif(at_or_before(which(as.Date(d$date) <= as.Date(ld) - 7))) else NULL
  m1 <- if (!daily && n > 1) dif(d$value[n - 1]) else NULL                       # kuukausisarjat: edellinen kuukausi
  y1 <- if (!daily) dif(d$value[match(sprintf("%d-%s", as.integer(substr(ld, 1, 4)) - 1, substr(ld, 6, 7)), d$date)]) else NULL
  if (daily && as.Date(ld) < Sys.Date() - 10) CHECKS <<- c(CHECKS, sprintf("%s: taulukon viimeisin havainto %s", id, ld))
  list(label = if (is.null(s$short)) s$label else s$short, date = ld, last = round(last, 4), chg = chg,
       unit = s$unit, dec = s$dec, d1 = d1, w1 = w1, m1 = m1, y1 = y1, ytd = dif(ytd_ref))
}
# tuottokayra: viimeisin, kuukausi sitten ja edellisen vuoden lopussa
# valtionvelan eraantymisprofiili (Valtiokonttori): nykyisen budjettitalouden velan kuoletukset vuosittain velkalajeittain, mrd. euroa
profile_data <- function(c) tryCatch({
  x <- fromJSON(get_text(paste0(VK_API, "redemptions")), simplifyVector = TRUE)
  yrs <- sort(unique(x$year)); yrs <- yrs[yrs <= max(x$year[x$redemptions > 0])]
  list(years = yrs, updated = max(x$lastUpdated), groups = lapply(c$products, function(p) {
    a <- tapply(x$redemptions[x$product == p$id], x$year[x$product == p$id], sum) / 1e9
    list(label = p$label, values = round(unname(ifelse(is.na(a[as.character(yrs)]), 0, a[as.character(yrs)])), 3)) }) |>
    Filter(f = function(g) sum(g$values) > 0))                               # velkalajit ilman kuoletuksia pois
}, error = function(e) { message("  VAROITUS eraantymisprofiili: ", conditionMessage(e)); NULL })

# refs: naytettavat vertailukayrat (oletus kaikki); level: vaakaviivana sarjan arvo viimeisimman kayran paivana (esim. talletuskorko)
curve_data <- function(c) {
  m <- lapply(c$maturities, function(k) { s <- list(id = paste0(c$id, "_", k), source = "ecb", flow = c$flow, key = sprintf(c$key, k),   # valimuisti kuvion tunnuksella: eri kayrien samat maturiteetit eivat sekoitu
    daily = TRUE, start = TABLE_START); message("  ", c$id, " ", k); x <- fetch_series(s); setNames(x, c("date", k)) })
  w <- Reduce(function(a, b) merge(a, b, by = "date"), m); w <- w[order(w$date), ]; w <- w[complete.cases(w), ]
  ld <- w$date[nrow(w)]
  pick <- function(k) if (length(k)) w[max(k), ] else NULL
  ref <- list(list(label = "Viimeisin", row = w[nrow(w), ]),
              list(label = "Kuukausi sitten", row = pick(which(as.Date(w$date) <= seq(as.Date(ld), by = "-1 month", length.out = 2)[2]))),
              list(label = "Vuoden lopussa", row = pick(which(substr(w$date, 1, 4) < substr(ld, 1, 4)))))
  if (!is.null(c$refs)) ref <- Filter(function(r) r$label %in% unlist(c$refs), ref)
  lines <- lapply(Filter(function(r) !is.null(r$row), ref), function(r)
    list(label = r$label, date = r$row$date, values = round(unname(unlist(r$row[unlist(c$maturities)])), 4)))
  if (!is.null(c$level)) {
    z <- fetch_series(list(id = paste0(c$id, "_taso"), source = "ecb", flow = c$level$flow, key = c$level$key, daily = TRUE, start = TABLE_START))
    z <- z[!is.na(z$value) & z$date <= ld, ]
    if (nrow(z)) lines <- c(lines, list(list(label = c$level$label, date = ld, values = rep(round(z$value[nrow(z)], 4), length(c$maturities)))))
    else CHECKS <<- c(CHECKS, paste0(c$id, ": vertailutason sarja puuttuu")) }
  list(maturities = unlist(c$maturities), labels = unlist(c$labels), lines = lines)
}

# ---------------------------------------------------------------------
# Ennustetaulukko (series.json: forecast.table): huoltotase, alijaama, tyottomyys ja inflaatio ennustajittain.
# Kotimaiset ennusteet kasin julkaistuista taulukoista; komissio (AMECO), OECD (Economic Outlook) ja IMF (WEO) rajapinnoista.
# Toteutunut vuosi Tilastokeskukselta. Puuttuva arvo jaa puuttuvaksi (ei arvioita).
# ---------------------------------------------------------------------
FC_VARS_AMECO <- list(bkt = c("AMECO_CHAPTER06-01", "OVGD", "0", "g"), yks = c("AMECO_CHAPTER02-01", "OCPH", "0", "g"), julk = c("AMECO_CHAPTER02-05", "OCTG", "0", "g"),
  inv = c("AMECO_CHAPTER03-01", "OIGT", "0", "g"), vienti = c("AMECO_CHAPTER09-01", "OXGS", "0", "g"), tuonti = c("AMECO_CHAPTER09-02", "OMGS", "0", "g"),
  rah = c("AMECO_CHAPTER16-03", "UBLG", "319", "l"), tyott = c("AMECO_CHAPTER01-03", "ZUTN", "0", "l"), ykhi = c("AMECO_CHAPTER02-04", "ZCPIH", "0", "g"))
fc_ameco <- function(ys) {
  upd <- NULL
  v <- lapply(FC_VARS_AMECO, function(a) {
    x <- fromJSON(get_text(paste0(AMECO_API, a[1], "?lang=EN&ref_area=FIN&item=", a[2], "&unit=", a[3], "&transformation=1")), simplifyVector = FALSE)
    upd <<- substr(x$updated, 1, 10)
    ids <- unlist(x$id); sz <- unlist(x$size); tp <- names(x$dimension$TIME_PERIOD$category$index); TT <- length(tp)
    cat <- lapply(ids, function(k) names(x$dimension[[k]]$category$index)); names(cat) <- ids
    blk <- list(); for (k in names(x$value)) { i <- as.integer(k); b <- i %/% TT; blk[[as.character(b)]][[tp[i %% TT + 1]]] <- as.numeric(x$value[[k]]) }
    ref0 <- NULL                                                    # yhdistelma, jossa REFERENCE = 0 (ei vertailua muihin maihin)
    for (b in names(blk)) { rem <- as.integer(b); comb <- list()
      for (j in rev(seq_len(length(ids) - 1))) { comb[[ids[j]]] <- cat[[ids[j]]][rem %% sz[j] + 1]; rem <- rem %/% sz[j] }
      if (identical(comb$REFERENCE, "0")) { ref0 <- blk[[b]]; break } }
    if (is.null(ref0)) ref0 <- blk[[1]]
    vapply(ys, function(y) { a1 <- ref0[[as.character(y)]]; a0 <- ref0[[as.character(y - 1)]]
      if (is.null(a1)) NA_real_ else if (a[4] == "l") a1 else if (is.null(a0)) NA_real_ else 100 * (a1 / a0 - 1) }, 0) })
  list(v = v, vintage = upd)
}
fc_oecd <- function(ys) {
  ms <- c(bkt = "GDPV_ANNPCT", yks = "CPV_ANNPCT", julk = "CGV_ANNPCT", inv = "ITV_ANNPCT", vienti = "XGSV_ANNPCT", tuonti = "MGSV_ANNPCT", rah = "NLGQ", tyott = "UNR", ykhi = "CPIH_YTYPCT")
  x <- read.csv(text = get_text(sprintf("https://sdmx.oecd.org/public/rest/data/OECD.ECO.MAD,DSD_EO@DF_EO,/FIN.%s.A?startPeriod=%d&endPeriod=%d&format=csvfile",
                                        paste(ms, collapse = "+"), min(ys), max(ys))), stringsAsFactors = FALSE)
  df <- get_text("https://sdmx.oecd.org/public/rest/dataflow/OECD.ECO.MAD/DSD_EO@DF_EO/latest")
  vin <- sub("No ", "", regmatches(df, regexpr("Economic Outlook (No )?[0-9]+", df)))   # nimi joko "Economic Outlook 119" tai "Economic Outlook No 120"
  v <- lapply(ms, function(m) vapply(ys, function(y) { z <- x$OBS_VALUE[x$MEASURE == m & x$TIME_PERIOD == y]; if (length(z)) as.numeric(z[1]) else NA_real_ }, 0))
  list(v = v, vintage = if (length(vin)) vin else NULL)
}
fc_imf <- function(ys) {
  ms <- c(bkt = "NGDP_RPCH", rah = "GGXCNL_NGDP", tyott = "LUR", ykhi = "PCPIPCH")
  v <- lapply(ms, function(m) { x <- fromJSON(get_text(sprintf("https://www.imf.org/external/datamapper/api/v1/%s/FIN", m)), simplifyVector = FALSE)
    f <- x$values[[m]]$FIN; vapply(ys, function(y) { z <- f[[as.character(y)]]; if (is.null(z)) NA_real_ else as.numeric(z) }, 0) })
  ind <- fromJSON(get_text("https://www.imf.org/external/datamapper/api/v1/indicators"), simplifyVector = FALSE)
  list(v = v, vintage = ind$indicators$NGDP_RPCH$source)
}
fc_hist <- function(from, to) {                                     # toteutuneet vuodet Tilastokeskukselta: huoltotaseen erien volyymimuutos ja julkinen rahoitusasema
  g <- function(code) { d <- fetch_series(list(id = paste0("fca_", code), source = "statfin", table = "ntp/132h.px", pick = list(taloustoimi_1_20180101 = code, contentscode = "tasmvv2015")))
    s <- tapply(d$value, substr(d$date, 1, 4), function(v) if (sum(!is.na(v)) == 4) sum(v) else NA)
    yy <- from:to; v <- vapply(yy, function(y) { a1 <- s[as.character(y)]; a0 <- s[as.character(y - 1)]; if (length(a1) && length(a0) && !is.na(a1) && !is.na(a0)) unname(100 * (a1 / a0 - 1)) else NA_real_ }, 0)
    list(years = yy, values = v) }
  out <- list(bkt = g("B1GMH"), yks = g("P3KS14_S15"), julk = g("P3KS13"), inv = g("P51K"), vienti = g("P6K"), tuonti = g("P7R"))
  nl <- Filter(function(x) x$id == "x_nl_s13", cfg$series)
  out$rah <- tryCatch({ d <- fetch_series(nl[[1]]); yy <- from:to                                  # liukuva neljan neljanneksen osuus: Q4 = vuosi
    list(years = yy, values = vapply(yy, function(y) { v <- d$value[d$date == paste0(y, "-Q4")]; if (length(v)) v else NA_real_ }, 0)) }, error = function(e) NULL)
  lapply(Filter(Negate(is.null), out), function(x) { k <- !is.na(x$values); list(years = as.integer(x$years[k]), values = round(x$values[k], 2)) })
}
fc_table <- function(T) {
  ys <- unlist(T$years); vf <- file.path(CACHE_DIR, "fc_auto.json"); dir.create(CACHE_DIR, showWarnings = FALSE)
  seen <- if (file.exists(vf)) fromJSON(vf, simplifyVector = FALSE) else list()
  rows <- T$rows
  for (a in T$auto) {
    f <- switch(a$src, ameco = fc_ameco, oecd = fc_oecd, imf = fc_imf); cf <- file.path(CACHE_DIR, paste0("fc_", a$src, ".json"))
    r <- tryCatch(f(ys), error = function(e) { message("  VAROITUS ennuste ", a$src, ": ", conditionMessage(e)); NULL })
    if (is.null(r) && file.exists(cf)) r <- fromJSON(cf, simplifyVector = FALSE)
    if (is.null(r)) next
    write(toJSON(r, auto_unbox = TRUE, digits = NA, null = "null", na = "null"), cf)
    vin <- if (is.null(r$vintage)) "" else as.character(r$vintage)
    dt <- if (identical(vin, a$vintage)) a$date else if (!is.null(seen[[a$src]]) && identical(seen[[a$src]]$vintage, vin)) seen[[a$src]]$date else format(Sys.Date())   # uusi ennustekierros: havaintopaiva
    seen[[a$src]] <- list(vintage = vin, date = dt)
    vv <- lapply(r$v, function(x) lapply(unlist(x), function(z) if (is.null(z) || is.na(z)) NULL else round(as.numeric(z), 2)))
    rows[[length(rows) + 1]] <- list(who = a$who, date = dt, url = a$url, auto = TRUE, v = vv)
  }
  write(toJSON(seen, auto_unbox = TRUE), vf)
  ks <- vapply(T$vars, function(v) v$k, ""); rows <- lapply(rows, function(r) { r$v <- r$v[names(r$v) %in% ks]; r })   # vain valittavat muuttujat
  T$rows <- rows; T$hist <- tryCatch(fc_hist(T$from, T$ay), error = function(e) { message("  VAROITUS ennusteen toteuma: ", conditionMessage(e)); NULL })
  T$auto <- NULL; T
}

# ---------------------------------------------------------------------
# Yllatysindeksi (kokeellinen, ks. yllatys.R): julkaistujen lukujen poikkeama AR-mallin odotuksesta. Lasketaan suhdannevalilehden
# lahtodatasta (raws), ja kuukausisarja on Kokeelliset-ryhman indikaattori (series.json: source "yllatys"); ryhmien osuudet
# osatekijakuvioon (contribs). Paivasarja, taulukko ja sarjojen tiedot tiedostoon yllatys.json.
# ---------------------------------------------------------------------
YL_OUT <- NULL; YL_DAYS <- NULL
yl_run <- function(raws) {
  yc <- cfg$yllatys; par <- modifyList(YL_PAR, yc[intersect(names(yc), names(YL_PAR))])
  tanaan <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "Europe/Helsinki"))
  sarjat <- lapply(yc$series, function(y) {
    d <- if (!is.null(raws[[y$id]])) raws[[y$id]] else fetch_series(ser_cfg(y$id))
    d <- d[grepl("^\\d{4}-\\d{2}$", d$date), ]
    if (!is.null(INTERP[[y$id]])) d$value[d$date %in% INTERP[[y$id]]] <- NA      # vain julkaistut luvut
    i0 <- per_idx(min(d$date), "M"); i1 <- per_idx(max(d$date), "M"); kk <- idx_per(i0:i1, "M")   # peräkkäiset kuukaudet, aukko = NA
    list(id = y$id, ryhma = y$group, tr = y$tr, viive = y$lag, kaannetty = isTRUE(y$invert), kk = kk, x = d$value[match(kk, d$date)]) })
  dir.create(CACHE_DIR, showWarnings = FALSE)                    # lahtodata talteen (toistettavuus, tests/yllatys.R)
  write.csv(do.call(rbind, lapply(sarjat, function(s) data.frame(id = s$id, kk = s$kk, x = s$x))), file.path(CACHE_DIR, "yllatys_data.csv"), row.names = FALSE)
  R <- yllatys_laske(sarjat, tanaan, par)
  message("Yllatysindeksi: ", round(tail(R$I$kokonais, 1), 1), " (", format(tanaan), ")")
  dg <- R$diag; message(paste(sprintf("  %-11s n=%3d eka=%s sd=%7.3f viim=%6.2f", dg$id, dg$n, dg$eka, dg$sd, dg$viim), collapse = "\n"))
  for (id in dg$id[is.na(dg$eka)]) CHECKS <<- c(CHECKS, sprintf("yllatysindeksi: sarjalla %s ei yllatyksia", id))
  for (id in intersect(names(INTERP), dg$id)) CHECKS <<- c(CHECKS, sprintf("yllatysindeksi: %s: %d puuttuvaa kuukautta jatettiin pois", id, length(INTERP[[id]])))
  gr <- colnames(R$I$ryhmat); r1 <- function(x) round(x, 1)
  lbl <- function(id) { s <- ser_cfg(id); if (!is.null(s$list)) s$list else if (!is.null(s$kname)) s$kname else s$label }
  TB <- R$taulu
  # yllatys.json (julkaistaan sivuston juureen): paiva- ja kuukausisarja, viimeisimmat julkaisut ja sarjojen tiedot
  YL_DAYS <<- list(start = format(R$I$pv[1]), groups = gr, tot = r1(R$I$kokonais), g = setNames(lapply(seq_along(gr), function(j) r1(R$I$ryhmat[, j])), gr))
  YL_OUT <<- list(alku = par$alku, hl = par$hl, cut = par$cut, calc = format(tanaan), kerroin = signif(R$I$kerroin, 6), groups = gr, now = r1(tail(R$I$kokonais, 1)),
       months = list(kk = R$kk$kk, pv = format(R$kk$pv), tot = r1(R$kk$kokonais), g = lapply(seq_along(gr), function(j) r1(R$kk$ryhmat[, j]))),
       table = lapply(seq_len(nrow(TB)), function(i) list(id = TB$id[i], label = lbl(TB$id[i]), group = TB$ryhma[i], tr = TB$tr[i], kk = TB$kk[i],
         julk = format(TB$julk[i]), x = signif(TB$x[i], 6), arvo = round(TB$arvo[i], 3), odotus = round(TB$odotus[i], 3), yllatys = round(TB$yllatys[i], 3),
         w = round(TB$w[i], 4), vaikutus = round(TB$vaikutus[i], 2))),
       diag = lapply(seq_len(nrow(dg)), function(i) list(id = dg$id[i], n = dg$n[i], first = dg$eka[i], sd = signif(dg$sd[i], 4))))
  ok <- R$kk$pv == kk_loppu(R$kk$kk)                             # vain paattyneet kuukaudet (kuluva kuukausi vain yllatys.json:ssa)
  list(df = data.frame(date = R$kk$kk[ok], value = R$kk$kokonais[ok]), groups = gr,
       g = lapply(seq_along(gr), function(j) data.frame(date = R$kk$kk[ok], value = R$kk$ryhmat[ok, j])))
}

for (set in cfg$sets) {
  freq <- set$freq
  members <- Filter(function(s) identical(s$set, set$id) && !isFALSE(s$enabled) && !isTRUE(s$tile) && !isTRUE(s$contrib) && is.null(s$decomp) && !isTRUE(s$validation) && !isTRUE(s$chart_only) && !isTRUE(s$table_only), cfg$series)
  # markkinaruudut: paivittaiset sarjat, viimeiset TILE_N havaintoa
  tiles <- lapply(Filter(function(s) identical(s$set, set$id) && isTRUE(s$tile) && !isFALSE(s$enabled), cfg$series), function(s) {
    message("  ruutu ", s$id); d <- tail(fetch_series(s), TILE_N + 1)
    list(id = s$id, label = s$label, unit = s$unit, dec = s$dec, abs = isTRUE(s$abs), dates = d$date, values = round(d$value, 4))
  })
  message("Setti ", set$id, " (", length(members), " sarjaa)")

  # 1) haetaan lahdesarjat, 2) johdetut erotukset (esim. korkokayra = 10 v - 3 kk)
  raws <- list()
  for (s in members) if (!(s$source %in% c("spread", "yllatys"))) { message("  ", s$id); raws[[s$id]] <- fetch_series(s) }
  YLR <- NULL                                       # yllatysindeksi muiden sarjojen julkaistuista luvuista; epaonnistuessa sarja jaa pois
  for (s in Filter(function(s) identical(s$source, "yllatys"), members)) {
    YLR <- tryCatch(yl_run(raws), error = function(e) { message("  VAROITUS yllatysindeksi: ", conditionMessage(e)); CHECKS <<- c(CHECKS, paste("yllatysindeksi:", conditionMessage(e))); NULL })
    if (is.null(YLR)) members <- Filter(function(m) !identical(m$id, s$id), members) else raws[[s$id]] <- YLR$df }
  for (s in members) if (s$source == "spread") {
    m <- merge(raws[[s$a]], raws[[s$b]], by = "date")
    raws[[s$id]] <- data.frame(date = m$date, value = m$value.x - m$value.y)
  }
  # kuvionakyma (esim. rahoitusmarkkinat): sarjat alkuperaisina arvoina, ei kelloa
  if (identical(set$view, "charts")) {
    from_y  <- if (!is.null(set$from)) set$from else Z_FROM
    last_i  <- max(vapply(raws, function(r) max(per_idx(r$date, freq)), numeric(1)))
    start_i <- per_idx(if (freq == "M") sprintf("%d-01", from_y) else sprintf("%d-Q1", from_y), freq)
    periods <- idx_per(start_i:last_i, freq)
    # tilannetaulukot (type = "table") ja tuottokayra (type = "curve") lasketaan valmiiksi
    charts_out <- lapply(set$charts, function(c) {
      if (identical(c$type, "table")) c$rows <- lapply(c$rows, function(r) { x <- c(r, snap_row(r$id, raws))
        if (!is.null(r$yty)) { d <- get_any(r$yty, raws); v <- d$value[match(x$date, d$date)]   # lisasarake toisesta sarjasta samalta kuukaudelta (esim. vuoden alusta)
          if (length(v) && !is.na(v)) x$ytyv <- round(v, 4) }
        x })
      if (identical(c$type, "curve")) c$curve <- curve_data(c)
      if (identical(c$type, "profile")) c$profile <- profile_data(c)
      c })
    # taulukkorivien historia kuukausisarjoina (paivadata: kuukauden viimeinen havainto) rivin valintaa varten
    tbl_ids <- unique(unlist(lapply(Filter(function(c) identical(c$type, "table"), set$charts), function(c) vapply(c$rows, function(r) r$id, ""))))
    hist <- lapply(tbl_ids, function(id) {
      d <- get_any(id, raws); d <- d[!is.na(d$value), ]
      if (all(nchar(d$date) == 10)) { d <- d[order(d$date), ]; m <- substr(d$date, 1, 7)
        d <- data.frame(date = unique(m), value = tapply(d$value, m, function(v) tail(v, 1))[unique(m)]) }
      list(id = paste0("h_", id), label = ser_cfg(id)$label, last = d$date[nrow(d)], values = r3(d$value[match(periods, d$date)])) })
    sets_out[[length(sets_out) + 1]] <- list(
      id = set$id, label = set$label, freq = freq, default = isTRUE(set$default), view = "charts",
      from = from_y, periods = periods, charts = charts_out, colors = set$colors, tiles = unname(tiles), summary = set$summary, kpis = set$kpis, topics = isTRUE(set$topics),
      series = c(unname(lapply(members, function(s) { r <- raws[[s$id]]
        list(id = s$id, label = s$label, last = r$date[nrow(r)], values = r3(r$value[match(periods, r$date)])) })), hist))
    next
  }
  # kasvunakyma (kansantalous): q/q- ja v/v-muutokset prosentteina, ei kelloa
  if (identical(set$view, "growth")) {
    from_y  <- if (!is.null(set$from)) set$from else 2015
    ser <- list(); rows <- list(); lag <- if (freq == "Q") 4 else 12
    for (s in members) {
      r <- preprocess(raws[[s$id]], s$handling, freq); v <- r$value; n <- length(v)
      dl <- if (isTRUE(s$diff)) function(x, k) x - c(rep(NA, k), x[seq_len(length(x) - k)]) else function(x, k) 100 * (x / c(rep(NA, k), x[seq_len(length(x) - k)]) - 1)   # diff: muutos %-yksikkoina (asteet)
      raws[[paste0(s$id, "_qq")]] <- data.frame(date = r$date, value = dl(v, 1))
      # v/v kuten virallisissa tilastoissa: tyopaivakorjatusta (yy_s_adj) tai alkuperaisesta (yy_raw) sarjasta
      ry <- if (!is.null(s$yy_s_adj)) { s2 <- s; s2$id <- paste0(s$id, "_", tolower(s$yy_s_adj)); s2$pick$s_adj <- s$yy_s_adj; fetch_series(s2) }
            else if (!is.null(s$yy_pick)) { s2 <- s; s2$id <- paste0(s$id, "_yyp"); s2$pick <- modifyList(s$pick, s$yy_pick); fetch_series(s2) }
            else if (isTRUE(s$yy_raw)) raws[[s$id]] else r
      vy <- ry$value; ny <- length(vy)
      raws[[paste0(s$id, "_yy")]] <- data.frame(date = ry$date, value = dl(vy, lag))
      ser[[length(ser) + 1]] <- list(id = paste0(s$id, "_qq"), label = paste(s$label, "q/q"))
      ser[[length(ser) + 1]] <- list(id = paste0(s$id, "_yy"), label = paste(s$label, "v/v"))
      # arvo ja hinta (kansantalouden tilinpito, volyymi viitevuoden hinnoin): kayvin hinnoin samasta taulusta,
      # hinta = implisiittisen hintaindeksin (arvo / volyymi) muutos; taulukon Arvo- ja Hinta-valinnat
      if (identical(s$table, "ntp/132h.px") && grepl("vv2015$", s$pick$contentscode)) {
        cpk <- function(cc, suf) { s3 <- s; s3$id <- paste0(s$id, suf); s3$pick <- modifyList(s$pick, list(contentscode = sub("vv2015$", "cp", cc))); fetch_series(s3) }
        cq <- cpk(s$pick$contentscode, "_cpq"); cy <- cpk(if (is.null(s$yy_pick)) s$pick$contentscode else s$yy_pick$contentscode, "_cpy")
        defl <- function(cp, vv, k) { m <- merge(cp, vv, by = "date"); m <- m[order(m$date), ]; data.frame(date = m$date, value = dl(m$value.x / m$value.y, k)) }
        raws[[paste0(s$id, "_cqq")]] <- data.frame(date = cq$date, value = dl(cq$value, 1))
        raws[[paste0(s$id, "_cyy")]] <- data.frame(date = cy$date, value = dl(cy$value, lag))
        raws[[paste0(s$id, "_pqq")]] <- defl(cq, data.frame(date = r$date, value = v), 1)
        raws[[paste0(s$id, "_pyy")]] <- defl(cy, ry, lag)
        for (k in c("cqq", "cyy", "pqq", "pyy")) ser[[length(ser) + 1]] <- list(id = paste0(s$id, "_", k), label = paste(s$label, k))
      }
      # in_table = false: sarja vain kuvioihin (esim. reaaliansiot ansiotason kuviossa), ei taulukkoon eika kelloon
      if (!isFALSE(s$in_table))
        rows[[length(rows) + 1]] <- list(id = s$id, label = s$label, group = s$group, neutral = isTRUE(s$neutral), invert = isTRUE(s$invert), sub = isTRUE(s$sub), gap_after = isTRUE(s$gap_after))
    }
    # kontribuutioryhmat (esim. BKT:n kysyntaerat, inflaation hyodykeryhmat), %-yks.;
    # jaannos = kokonaismuutos - erien summa, jos kokonaissarjalla on residual-nimi
    cmem <- Filter(function(s) identical(s$set, set$id) && isTRUE(s$contrib) && !isFALSE(s$enabled), cfg$series)
    grp_of <- function(s) if (is.null(s$contrib_group)) "bkt" else s$contrib_group
    for (s in cmem) { message("  ", s$id); raws[[s$id]] <- fetch_series(s); ser[[length(ser) + 1]] <- list(id = s$id, label = s$label) }
    # chart_only: tasosarjat rivikohtaisiin kuvioihin (esim. asuntojen hinnat ja kaupat alueittain), ei taulukkoon eika kelloon
    xmem <- Filter(function(s) identical(s$set, set$id) && isTRUE(s$chart_only) && !isFALSE(s$enabled), cfg$series)
    mser <- list()                                 # monthly: kuukausisarja neljannesnakymaan omalla kuukausiakselilla (esim. inflaatio)
    for (s in xmem) { message("  ", s$id); raws[[s$id]] <- fetch_series(s)
      if (isTRUE(s[["monthly"]])) mser[[length(mser) + 1]] <- list(id = s$id, label = s$label) else ser[[length(ser) + 1]] <- list(id = s$id, label = s$label) }
    for (g in unique(vapply(cmem, grp_of, ""))) {
      gm <- Filter(function(s) grp_of(s) == g, cmem)
      totS <- Filter(function(s) isTRUE(s$contrib_total), gm)[[1]]
      if (is.null(totS$residual)) next
      parts <- vapply(Filter(function(s) !isTRUE(s$contrib_total), gm), function(s) s$id, "")
      m <- Reduce(function(a, b) merge(a, b, by = "date"), lapply(c(totS$id, parts), function(id) setNames(raws[[id]], c("date", id))))
      rid <- if (g == "bkt") "k_muu" else paste0("k_muu_", g)
      raws[[rid]] <- data.frame(date = m$date, value = m[[totS$id]] - rowSums(m[parts]))
      ser[[length(ser) + 1]] <- list(id = rid, label = totS$residual)
    }
    # tyottomien maaran vuosimuutoksen hajotelma (tyovoimatutkimus), tyovoiman kautta:
    # U = L*u, L = P*a (a = (E+U)/P tyovoimaosuus, u = U/L tyottomyysaste)
    # => dU = dP*a0*u0 + P1*da*u0 + L1*du; tyovoimaan tulijoista oletetaan tyottomiksi sama osuus kuin tyovoimasta (u0),
    #    joten osallistumisen ja tyollisyyden erat eivat kumoa toisiaan. Summautuu tarkasti julkaistuilla (pyoristetyilla) luvuilla
    dmem <- Filter(function(s) identical(s$set, set$id) && !is.null(s$decomp) && !isFALSE(s$enabled), cfg$series)
    if (length(dmem)) {
      dd <- lapply(dmem, function(s) { message("  ", s$id); setNames(fetch_series(s), c("date", s$decomp)) })
      m <- Reduce(function(a, b) merge(a, b, by = "date"), dd); m <- m[order(m$date), ]
      j <- match(idx_per(per_idx(m$date, freq) - lag, freq), m$date)
      P0 <- m$P[j]; P1 <- m$P
      L0 <- m$E[j] + m$U[j]; L1 <- m$E + m$U; u0 <- m$U[j] / L0
      dec <- list(tu_d      = m$U - m$U[j],
                  tu_vaesto = (P1 - P0) * m$U[j] / P0,
                  tu_osall  = P1 * (L1 / P1 - L0 / P0) * u0,
                  tu_tyoll  = L1 * (m$U / L1 - u0))
      labs <- c(tu_d = "Työttömien määrän muutos", tu_vaesto = "Väestönkasvu",
                tu_osall = "Työvoimaosuus", tu_tyoll = "Työttömyysaste")
      for (k in names(dec)) {
        raws[[k]] <- data.frame(date = m$date, value = dec[[k]])
        ser[[length(ser) + 1]] <- list(id = k, label = labs[[k]])
      }
    }
    # erittelysivut (series.json: detail): rivin osaerat neljana versiona (volyymi ja kaypa, tyopaivakorjattu ja kausitasoitettu);
    # sivulla v/v tyopaivakorjatusta, q/q kausitasoitetusta, hinta = kaypa / volyymi
    DET_CC <- c("tyopvv2015", "tyopcp", "kausitvv2015", "kausitcp"); det_out <- list()
    for (ek in names(set$detail)) { E <- set$detail[[ek]]; codes <- vapply(E$rows, function(r) nz(r$code, ""), "")
      if (!is.null(E$measures)) {                 # yleinen erittely: mittarit x muutostavat x rivit, kukin oma valintansa (base < mittari < muutostapa < rivi)
        cb <- list()
        for (m in E$measures) for (md in names(m$modes)) for (i in seq_along(E$rows)) {
          pk <- modifyList(modifyList(modifyList(nz(E$base, list()), nz(m$pick, list())), nz(m$modes[[md]]$pick, list())), nz(E$rows[[i]]$pick, list()))
          cb[[length(cb) + 1]] <- list(id = sprintf("d_%s_%s_%s_%d", ek, m$k, md, i - 1), pick = pk, label = E$rows[[i]]$label) }
        vs <- unique(unlist(lapply(cb, function(x) names(x$pick))))
        sel <- setNames(lapply(vs, function(v) unique(unlist(lapply(cb, function(x) x$pick[[v]])))), vs)
        C <- tryCatch(fetch_px_cube(E$table, sel), error = function(e) { message("  VAROITUS erittely ", ek, ": ", conditionMessage(e)); NULL })
        if (is.null(C)) { CHECKS <- c(CHECKS, sprintf("Erittely %s: haku epaonnistui", ek)); next }
        for (x in cb) { d0 <- px_extract(C, x$pick); if (all(is.na(d0$value))) next   # julkaisematon yhdistelma (esim. kausitasoitus uusille alasektoreille)
          raws[[x$id]] <- d0                                          # kuukausierittely (freq M) kuukausiakselille
          if (identical(E$freq, "M")) mser[[length(mser) + 1]] <- list(id = x$id, label = x$label) else ser[[length(ser) + 1]] <- list(id = x$id, label = x$label) }
        det_out[[ek]] <- E; next }
      X <- tryCatch(fetch_px_multi(E$table, E$dim, codes, DET_CC, nz(E$base, list())), error = function(e) { message("  VAROITUS erittely ", ek, ": ", conditionMessage(e)); NULL })
      if (is.null(X)) { CHECKS <- c(CHECKS, sprintf("Erittely %s: haku epaonnistui", ek)); next }
      for (r in E$rows) for (cc in DET_CC) { k <- paste(r$code, cc, sep = "|"); if (is.null(X[[k]])) next
        id <- paste0("d_", ek, "_", r$code, "_", cc); raws[[id]] <- X[[k]]; ser[[length(ser) + 1]] <- list(id = id, label = paste0(r$label, " (", cc, ")")) }
      det_out[[ek]] <- E }
    last_i  <- max(vapply(members, function(s) max(per_idx(raws[[s$id]]$date, freq)), numeric(1)))
    start_i <- per_idx(if (freq == "M") sprintf("%d-01", from_y) else sprintf("%d-Q1", from_y), freq)
    # vain kuvioissa olevan sarjan havainto voi olla tuoreempi kuin taulukon sarjat (esim. inflaatio-odotukset ennen BKT:tä): akseli jatkuu siihen,
    # ja pmain kertoo taulukon ja muiden kuvioiden jaksojen määrän
    ser_i   <- unlist(lapply(ser, function(x) { r <- raws[[x$id]]; d <- r$date[!is.na(r$value)]; if (length(d) && (freq == "M") != grepl("-Q", d[length(d)])) max(per_idx(d, freq)) else NULL }))
    pmain   <- length(start_i:last_i)
    periods <- idx_per(start_i:max(last_i, min(c(max(c(ser_i, last_i)), last_i + 2))), freq)
    fc <- set$forecast                             # BKT-ennusteet (series.json, kasin): toteutunut vuosikasvu alkuperaisesta sarjasta
    if (!is.null(fc)) {
      d <- fetch_series(list(id = "bkt_vuosi", source = "statfin", table = "ntp/132h.px",
                             pick = list(taloustoimi_1_20180101 = "B1GMH", contentscode = "tasmvv2015")))
      ys <- tapply(d$value, substr(d$date, 1, 4), function(v) if (sum(!is.na(v)) == 4) sum(v) else NA)
      ys <- ys[!is.na(ys)]; g <- 100 * (ys[-1] / ys[-length(ys)] - 1)
      g <- g[as.integer(names(g)) >= fc$from]
      fc$actual <- list(years = as.integer(names(g)), values = round(unname(as.numeric(g)), 2))
      nd <- max(as.Date(vapply(fc$rows, function(r) r$date, "")))
      if (as.numeric(Sys.Date() - nd) > 60) CHECKS <- c(CHECKS, sprintf("BKT-ennusteet: uusin ennuste %s, päivitä series.json", format(nd, "%d.%m.%Y")))
      if (!is.null(fc$table)) fc$table <- fc_table(fc$table)
    }
    mper <- NULL; mser_out <- NULL
    if (length(mser)) {
      ml <- max(unlist(lapply(mser, function(x) { r <- raws[[x$id]]; r$date[!is.na(r$value)] })))
      mper <- idx_per(per_idx(sprintf("%d-01", from_y), "M"):per_idx(ml, "M"), "M")
      mser_out <- unname(lapply(mser, function(x) { r <- raws[[x$id]]
        list(id = x$id, label = x$label, last = r$date[max(which(!is.na(r$value)))], values = r3(r$value[match(mper, r$date)])) }))
    }
    sets_out[[length(sets_out) + 1]] <- list(
      id = set$id, label = set$label, freq = freq, default = isTRUE(set$default), view = "charts",
      from = from_y, periods = periods, pmain = pmain, charts = set$charts, colors = set$colors, forecast = fc,
      growth = unname(rows), tabs = set$tabs, kpis = set$kpis,   # kasvunakyma: taulukko ja kuviot (ei karttaa), alavalilehdet
      detail = if (length(det_out)) det_out else NULL,
      series = unname(lapply(ser, function(x) { r <- raws[[x$id]]
        list(id = x$id, label = x$label, last = r$date[max(which(!is.na(r$value)))], values = r3(r$value[match(periods, r$date)])) })),
      mperiods = mper, mseries = mser_out)
    next
  }
  clock_members <- Filter(function(s) !isFALSE(s$in_clock), members)
  res <- lapply(clock_members, function(s)
    clock_series(preprocess(raws[[s$id]], s$handling, freq), s, freq))

  last_all  <- vapply(res, function(r) max(per_idx(r$date, freq)), numeric(1))
  start_i   <- per_idx(if (freq == "M") sprintf("%d-01", Z_FROM) else sprintf("%d-Q1", Z_FROM), freq)
  periods_i <- start_i:max(last_all)
  periods   <- idx_per(periods_i, freq)

  align <- function(r, col) { v <- r[[col]][match(periods, r$date)]; r3(v) }

  inds <- Map(function(s, r) {
    lp <- r$date[nrow(r)]; rw <- raws[[s$id]]            # julkaistu arvo ennen esikasittelya
    list(id = s$id, label = s$label, list = if (is.null(s$list)) s$label else s$list,   # list: lyhyt nimi ryhman sisalla
         map = s$kname,                                                          # map: kartan lyhyt nimi useaa valittaessa
         group = s$group, kind = s$kind, unit = s$unit, raw_desc = s$raw_desc, ts_note = s$ts_note,   # ts_note: aikasarjakuvion oma selite
         invert = isTRUE(s$invert), in_composite = !isFALSE(s$in_composite), trend_label = s$trend_label, trend_note = s$trend_note,
         last = lp, last_raw = round(r$raw[nrow(r)], 2),
         level = align(r, "level"), change = align(r, "change"), raw = r3((if (is.null(s$raw_scale)) 1 else s$raw_scale) * rw$value[match(periods, rw$date)]),
         trend = r3((if (is.null(s$raw_scale)) 1 else s$raw_scale) * r$trend[match(periods, r$date)]),
         # kausitasoitettu taso omassa yksikossa (STL), jos lahde on kausitasoittamaton
         sa = if (s$handling %in% c("sa", "sa_trend")) { a <- preprocess(rw, "sa", freq)
           r3((if (is.null(s$raw_scale)) 1 else s$raw_scale) * a$value[match(periods, a$date)]) } else NULL)
  }, clock_members, res)

  # kokonaisindikaattori: keskiarvo jaksoilta, joilla kaikki mukana olevat sarjat ovat saatavilla;
  # uusimmille jaksoille ennakkoluku, kun vahintaan COMP_MIN sarjoista on saatavilla: puuttuva sarja jatkaa viimeista muutostaan
  # vaimennettuna (PRE_D kuukaudessa, enintaan kaksi kuukautta), koostumus ei muutu. Raja 0.55 = 10/18 sarjaa: kyselyt ja tyomarkkinat (30.12.2026, aiemmin 0.75).
  # Takautuva testi 1/2016-3/2026, tasot laskettu kuhunkin kuukauteen katkaistusta datasta, vertailu saman kuukauden taydelliseen lukuun:
  # 10/18 jatkettuna suunta oikein 94 %, vaihe 93 %; 10/18 viimeisella arvolla 91 % ja 87 %; 14/18 viimeisella arvolla (aiempi tapa) 95 % ja 92 %.
  COMP_MIN <- 0.55; PRE_D <- 0.8
  comp_ids <- which(vapply(inds, function(x) x$in_composite, logical(1)))
  L <- sapply(inds[comp_ids], function(x) unlist(lapply(x$level, function(v) if (is.null(v)) NA else v)))
  full_lvl <- rowMeans(L)                            # NA jos yksikin puuttuu
  i_full <- max(which(!is.na(full_lvl))); comp_lvl <- full_lvl; comp_prelim <- list()
  Lf <- L; for (j in seq_len(ncol(L))) { k <- max(which(!is.na(L[, j]))); if (k < nrow(L)) { m <- if (k > 1 && !is.na(L[k - 1, j])) L[k, j] - L[k - 1, j] else 0
    Lf[(k + 1):nrow(L), j] <- L[k, j] + PRE_D * pmin(seq_len(nrow(L) - k), 2) * m } }
  for (i in seq_len(nrow(L))[-seq_len(i_full)]) {    # perakkaiset jaksot taydellisen jalkeen
    av <- sum(!is.na(L[i, ])); if (av / ncol(L) < COMP_MIN) break
    comp_lvl[i] <- mean(Lf[i, ])
    comp_prelim[[length(comp_prelim) + 1]] <- list(period = periods[i], avail = av, n = ncol(L),
      missing = unname(vapply(inds[comp_ids][is.na(L[i, ])], function(x) x$label, ""))) }
  dl <- c(NA, diff(comp_lvl))
  comp_chg <- dl / sd(c(NA, diff(full_lvl)), na.rm = TRUE)   # skaalaus taydellisista jaksoista
  comp_last <- periods[max(which(!is.na(comp_lvl)))]

  # indikaattorikohtaiset osatekijakuviot, laskutapa set$contribs[[ryhma]]$calc:
  #   direct   : sarja sellaisenaan * scale (luottamusindikaattorin kysymykset)
  #   additive : summautuvat tasot (esim. kerrosala), osa = 100 * dX / T_t-12
  #   weighted : indeksit ja painot (wpick), osa = w_t-12 * dI / T_t-12; jaannos = kokonaismuutos - osat
  cmem <- Filter(function(s) identical(s$set, set$id) && isTRUE(s$contrib) && !isFALSE(s$enabled), cfg$series)
  cser <- list()
  add_c <- function(id, label, d) { ok <- which(!is.na(d$value))
    cser[[length(cser) + 1]] <<- list(id = id, label = label, last = d$date[max(ok)], values = r3(d$value[match(periods, d$date)])) }
  lagd <- function(dates) idx_per(per_idx(dates, freq) - (if (freq == "M") 12 else 4), freq)
  mav  <- function(v, k) if (k <= 1) v else as.numeric(stats::filter(v, rep(1 / k, k), sides = 1))
  for (g in unique(vapply(cmem, function(s) s$contrib_group, ""))) {
    cc <- set$contribs[[g]]; calc <- if (is.null(cc$calc)) "direct" else cc$calc
    gm <- Filter(function(s) identical(s$contrib_group, g), cmem)
    R <- lapply(gm, function(s) { message("  ", s$id); fetch_series(s) }); names(R) <- vapply(gm, function(s) s$id, "")
    if (calc == "direct") {
      for (s in gm) { d <- R[[s$id]]; d$value <- (if (is.null(s$scale)) 1 else s$scale) * d$value; add_c(s$id, s$label, d) }
      next
    }
    tot <- Filter(function(s) isTRUE(s$contrib_total), gm)[[1]]; parts <- Filter(function(s) !isTRUE(s$contrib_total), gm)
    dates <- R[[tot$id]]$date; j <- match(lagd(dates), dates)
    T1 <- R[[tot$id]]$value; T0 <- T1[j]
    val <- function(id, d = R[[id]]) d$value[match(dates, d$date)]
    if (calc == "level") {                         # tasot pinottuina (esim. konkurssit 12 kk summana), kokonaisen vuosimuutos erikseen
      add_c(tot$id, tot$label, data.frame(date = dates, value = T1))
      add_c(paste0(tot$id, "_yy"), paste(tot$label, "v/v"), data.frame(date = dates, value = 100 * (T1 / T0 - 1)))
      S <- 0
      for (s in parts) { X1 <- val(s$id); S <- S + X1; add_c(s$id, s$label, data.frame(date = dates, value = X1)) }
      if (!is.null(cc$residual)) add_c(paste0(tot$id, "_muu"), cc$residual, data.frame(date = dates, value = T1 - S))
      next
    }
    pv <- lapply(parts, function(s) { X1 <- val(s$id); X0 <- X1[j]
      if (calc == "additive") return(100 * (X1 - X0) / T0)
      w <- fetch_series(modifyList(s, list(id = paste0(s$id, "_w"), pick = modifyList(s$pick, list(contentscode = s$wpick)))))
      val(NULL, w)[j] * (X1 - X0) / T0 })
    line <- 100 * (T1 / T0 - 1); k <- if (is.null(cc$ma)) 1 else cc$ma
    add_c(tot$id, tot$label, data.frame(date = dates, value = mav(line, k)))
    for (i in seq_along(parts)) add_c(parts[[i]]$id, parts[[i]]$label, data.frame(date = dates, value = mav(pv[[i]], k)))
    if (!is.null(cc$residual)) add_c(paste0(tot$id, "_muu"), cc$residual, data.frame(date = dates, value = mav(line - Reduce(`+`, pv), k)))
  }

  if (!is.null(YLR)) {                              # yllatysindeksin osatekijakuvio: ryhmien osuudet (summautuvat indeksiin)
    add_c("yl_tot", "Yllätysindeksi", YLR$df)
    for (j in seq_along(YLR$groups)) add_c(paste0("yl_g", j), YLR$groups[j], YLR$g[[j]]) }

  # vertailu BKT:hen: BKT:n trendipoikkeama (sama menetelma, neljannesvuosittain) ja kokonaisindikaattorin
  # neljanneskeskiarvo; sarjat kuukausiakselilla neljanneksen viimeiselle kuukaudelle
  vmem <- Filter(function(s) identical(s$set, set$id) && isTRUE(s$validation), cfg$series)
  contribs <- set$contribs
  if (length(vmem) && freq == "M") {
    vs <- vmem[[1]]; message("  ", vs$id)
    g <- clock_series(fetch_series(vs), modifyList(vs, list(kind = "volume", invert = FALSE)), "Q")
    qq <- sprintf("%s-Q%d", substr(periods, 1, 4), (as.integer(substr(periods, 6, 7)) - 1) %/% 3 + 1)
    cq <- tapply(comp_lvl, qq, function(v) if (sum(!is.na(v)) == 3) mean(v) else NA)
    qm <- function(q) sprintf("%s-%02d", substr(q, 1, 4), 3 * as.integer(substr(q, 7, 7)))
    both <- intersect(names(cq)[!is.na(cq)], g$date)
    r_all <- cor(cq[both], g$level[match(both, g$date)])
    ex <- both[!substr(both, 1, 4) %in% c("2020", "2021")]
    r_ex <- cor(cq[ex], g$level[match(ex, g$date)])
    cser[[length(cser) + 1]] <- list(id = "val_comp", label = "Kokonaisindikaattori (neljänneksen ka.)", last = qm(tail(both, 1)),
      values = r3(ifelse(as.integer(substr(periods, 6, 7)) %% 3 == 0, unname(cq[qq]), NA)))
    cser[[length(cser) + 1]] <- list(id = "val_gdp", label = "BKT:n trendipoikkeama", last = qm(tail(g$date, 1)),
      values = r3(g$level[match(periods, qm(g$date))]))
    sg <- round(100 * mean(sign(cq[both]) == sign(g$level[match(both, g$date)])))
    VALID_TXT <<- sprintf(   # vertailu BKT:hen menetelmakuvaukseen (kuvio poistettu sivulta)
      paste0(" Kokonaisindikaattorin neljännesvuosikeskiarvon korrelaatio BKT:n trendipoikkeamaan %s–%s on %s (ilman vuosia 2020–21 %s),",
             " ja etumerkki on sama %d prosentissa neljänneksistä. Vertailu tehdään nykyisillä, jo tarkentuneilla luvuilla, joten se kuvaa",
             " indikaattorin kykyä kuvata suhdannetta jälkikäteen, ei sen ennakoivuutta."),
      substr(both[1], 1, 4), substr(tail(both, 1), 1, 4),
      sub(".", ",", sprintf("%.2f", r_all), fixed = TRUE), sub(".", ",", sprintf("%.2f", r_ex), fixed = TRUE), sg)
    message(sprintf("  Kokonaisindikaattori vs BKT: r = %.2f (ilman 2020-21 %.2f)", r_all, r_ex))
    # viiveet ja kaannepisteet (vaatii yhtenaisen neljannesjonon)
    qi <- as.integer(substr(both, 1, 4)) * 4 + as.integer(substr(both, 7, 7))
    if (all(diff(qi) == 1)) {
      ca <- unname(cq[both]); cb <- g$level[match(both, g$date)]; nb <- length(ca)
      lagc <- function(L) if (L >= 0) cor(ca[1:(nb - L)], cb[(1 + L):nb]) else cor(ca[(1 - L):nb], cb[1:(nb + L)])   # L > 0: indikaattori edella
      rl <- vapply(-2:2, lagc, 0); names(rl) <- -2:2; Lb <- as.integer(names(rl)[which.max(rl)])
      # kaannepiste: neljanneksen arvo on suurin tai pienin +-3 neljanneksen ikkunassa; perakkaiset samanlaiset yhdistetaan
      tps <- function(x, k = 3) { o <- list()
        for (i in (k + 1):(length(x) - k)) { w <- x[(i - k):(i + k)]; ty <- if (x[i] == max(w)) "P" else if (x[i] == min(w)) "T" else next
          m <- length(o); if (m && o[[m]]$ty == ty) { if ((ty == "P" && x[i] > x[o[[m]]$i]) || (ty == "T" && x[i] < x[o[[m]]$i])) o[[m]] <- list(i = i, ty = ty) }
          else o[[m + 1]] <- list(i = i, ty = ty) }
        o }
      ta <- tps(ca); tb <- tps(cb)
      lead <- unlist(lapply(tb, function(b) { c <- Filter(function(a) a$ty == b$ty && abs(a$i - b$i) <= 4, ta)
        if (!length(c)) return(NULL); j <- c[[which.min(vapply(c, function(a) abs(a$i - b$i), 0))]]$i; b$i - j }))
      tpo <- function(o) lapply(o, function(z) list(p = qm(both[z$i]), ty = z$ty))
      cser[[length(cser) - 1]]$tp <- tpo(ta); cser[[length(cser)]]$tp <- tpo(tb)
      f2 <- function(x) sub(".", ",", sprintf("%.2f", x), fixed = TRUE)
      nq <- function(k) if (k == 1) "yhden neljänneksen" else paste(c("kahden", "kolmen", "neljän")[k - 1], "neljänneksen")
      ld <- if (!length(lead)) "" else {
        md <- stats::median(lead); rg <- range(lead)
        sprintf(paste0(" Indikaattorin %d käännepisteestä %d osuu BKT:n käännepisteeseen enintään vuoden etäisyydellä. Mediaaniviive on %s,",
                       " ja indikaattori on enintään %s ja enintään %s.%s"),
          length(ta), length(lead),
          if (md == 0) "nolla" else sprintf("%s %s", nq(abs(md)), if (md > 0) "edellä" else "jäljessä"),
          if (rg[1] < 0) paste(nq(-rg[1]), "jäljessä") else "samalla neljänneksellä", if (rg[2] > 0) paste(nq(rg[2]), "edellä") else "samalla neljänneksellä",
          if (length(tb) > length(lead)) sprintf(" BKT:ssä on lisäksi %d lyhyttä käännettä, joita indikaattori ei erota.", length(tb) - length(lead)) else "") }
      VALID_TXT <<- sub(" Vertailu tehdään", paste0(sprintf(" Korrelaatio on suurin, kun indikaattori on %s (%s); neljänneksen edellä %s ja jäljessä %s.",
        if (Lb == 0) "samalla neljänneksellä" else sprintf("%s %s", nq(abs(Lb)), if (Lb > 0) "edellä" else "jäljessä"),
        f2(max(rl)), f2(rl[["1"]]), f2(rl[["-1"]])), ld, " Käännepiste on neljännes, jonka arvo on suurin tai pienin seitsemän neljänneksen ikkunassa (kolme neljännestä kummallakin puolella).", " Vertailu tehdään"), VALID_TXT, fixed = TRUE)
      message(sprintf("  viiveet %s; kaannepisteet %d/%d, viive %s", paste(sprintf("%s:%.2f", names(rl), rl), collapse = " "), length(lead), length(tb), paste(lead, collapse = ",")))
    }
  }

  sets_out[[length(sets_out) + 1]] <- list(
    id = set$id, label = set$label, freq = freq, default = isTRUE(set$default),
    tail = TAIL_N[[freq]], groups = set$groups, lead = set$lead, periods = periods,
    composite = list(last = comp_last, level = r3(comp_lvl), change = r3(comp_chg), prelim = comp_prelim, min = ceiling(COMP_MIN * ncol(L)), pre_d = PRE_D),
    indicators = unname(inds), series = unname(cser), contribs = contribs)
}

# ---------------------------------------------------------------------
# Lahdeluettelo generoidaan kaytossa olevista sarjoista: tuntematon koodi -> tarkistushuomio
# ---------------------------------------------------------------------
SRC_NAMES <- list(
  statfin  = list(.n = "Tilastokeskus", ntp = "kansantalouden tilinpito", tpulk = "tavaroiden ja palveluiden ulkomaankauppa", jtume = "julkisyhteisöjen tulot ja menot", jyev = "julkisyhteisöjen velka", rtp = "rahoitustilinpito",
                  tyti = "työvoimatutkimus", atp = "avoimet työpaikat", tyonv = "työnvälitystilasto", ati = "ansiotasoindeksi",
                  ktps = "palkkasummakuvaajat", khi = "kuluttajahintaindeksi", kbar = "kuluttajien luottamus",
                  ashi = "osakeasuntojen hinnat", asvu = "asuntojen vuokrat", raku = "rakennus- ja asuntotuotanto",
                  rlv = "rakentamisen liikevaihtokuvaaja", rki = "rakennuskustannusindeksi", uvliik = "ulkomaan meriliikenne", ttvi = "teollisuustuotanto", teul = "teollisuuden uudet tilaukset",
                  ktkk = "tuotannon suhdannekuvaaja", kony = "konkurssit",
                  plv = "palvelualojen liikevaihtokuvaaja", merek = "ajoneuvojen ensirekisteröinnit"),
  eurostat = list(.n = "Eurostat", ei_bsin_m_r2 = "Euroopan komission luottamuskyselyt", ei_bsbu_m_r2 = "Euroopan komission luottamuskyselyt",
                  ei_bsrt_m_r2 = "Euroopan komission luottamuskyselyt", ei_bsse_m_r2 = "Euroopan komission luottamuskyselyt", ei_bssi_m_r2 = "talouden ilmapiiri-indikaattori",
                  ei_bsin_q_r2 = "kapasiteetin käyttöaste", sts_trtu_m = "vähittäiskaupan liikevaihto", sts_setu_m = "palvelujen liikevaihto",
                  prc_hicp_minr = "YKHI", prc_hicp_iw = "YKHI-painot", namq_10_gdp = "BKT vertailumaissa", namq_10_lp_ulc = "yksikkötyökustannukset",
                  bop_c6_q = "maksutase", ext_st_27_2020msbec = "tavarakauppa", gov_10q_ggnfa = "julkisyhteisöjen verotulot"),
  bof      = list(.n = "Suomen Pankki", .all = "luotonanto, lainojen korot ja pörssiosakkeet"),
  ecb      = list(.n = "EKP", FM = "markkinakorot", EST = "€STR", YC = "tuottokäyrä", IRS = "valtionlainojen korot", EXR = "valuuttakurssit",
                  CISS = "rahoitusstressi", CLIFS = "rahoitusstressi", BLS = "pankkien luotonantokysely", SPF = "ammattiennustajien kysely",
                  ILM = "Eurojärjestelmän viikkotase", BSI = "rahan määrä ja luotonanto"),
  wb       = list(.n = "Maailmanpankki", .all = "raaka-aineiden hinnat, Pink Sheet"),
  xlsx     = list(.n = "Caldara, Iacoviello ym.", tpu = "kauppapoliittisen epävarmuuden indeksi", gpr = "geopoliittisen riskin indeksi"),
  stoxx    = list(.n = "STOXX", .all = "VSTOXX-volatiliteetti-indeksi"),
  vero     = list(.n = "Verohallinto", Verotulojen_kehitys = "verokertymät", Tulorekisteri = "ennakonpidätyksen alaiset ansiotulot (tulorekisteri)"),
  vk       = list(.n = "Valtiokonttori", vk = "valtionvelka", kt = "kuntien ja hyvinvointialueiden talous"),
  lam      = list(.n = "Fintraffic", lam = "LAM-liikennemäärät, Digitraffic", rail = "junaliikenne, Digitraffic"),
  gtrends  = list(.n = "Google", .all = "Google Trends -hakuindeksi"),
  ameco    = list(.n = "Euroopan komissio", .all = "AMECO, rakenteellinen työttömyys (NAWRU)"),
  fred     = list(.n = "FRED", EUEPUINDXM = "talouspoliittisen epävarmuuden indeksi", GS10 = "Yhdysvaltain korot © OECD",
                  FEDFUNDS = "Yhdysvaltain korot © OECD", IRLTLT01JPM156N = "Japanin korot © OECD", IRSTCI01JPM156N = "Japanin korot © OECD",
                  DCOILBRENTEU = "Brent ja WTI © EIA", DCOILWTICO = "Brent ja WTI © EIA", VIXCLS = "VIX-volatiliteetti-indeksi © Cboe"))
src_used <- list()
src_add <- function(p, code) {
  nm <- SRC_NAMES[[p]]; it <- if (!is.null(nm$.all)) nm$.all else nm[[code]]
  if (is.null(it)) { CHECKS <<- c(CHECKS, sprintf("lähdeluettelo: nimi puuttuu (%s %s)", p, code)); return() }
  src_used[[p]] <<- unique(c(src_used[[p]], it)) }
src_walk <- function(x) {
  if (!is.list(x)) return()
  sc <- x$source
  if (!is.null(sc)) {
    if (sc == "statfin" && !is.null(x$px_base)) src_add("vero", sub("/.*", "", x$table))
    else if (sc == "statfin" || (sc == "splice" && !is.null(x$table))) src_add("statfin", sub("/.*", "", x$table))
    else if (sc == "jt_decomp") { src_add("statfin", "jtume"); src_add("statfin", "jyev"); src_add("statfin", "ntp") }
    else if (sc == "tel_ret") { src_add("statfin", "rtp"); src_add("statfin", "jtume") }
    else if (sc == "jk_decomp") src_add("statfin", "jtume")
    else if (sc == "eurostat") src_add("eurostat", x$ds)
    else if (sc == "ecb") src_add("ecb", x$flow)
    else if (sc == "fred") src_add("fred", x$fred_id)
    else if (sc == "lam") src_add("lam", "lam")
    else if (sc == "rail") src_add("lam", "rail")
    else if (sc %in% c("bof", "wb", "stoxx", "ameco", "gtrends")) src_add(sc, "")
    else if (sc %in% c("vk", "kt")) src_add("vk", sc)
    else if (sc == "ntp_ctrb") src_add("statfin", "ntp")
    else if (sc == "hhi_ctrb") src_add("statfin", "ntp")
    else if (sc == "khi_ctrb") src_add("statfin", "khi")
    else if (sc == "xlsx") src_add("xlsx", x$src_key)
    else if (sc == "gdp_np") src_add("statfin", "ntp")
    else if (sc == "hicp_ctrb") { src_add("eurostat", "prc_hicp_minr"); src_add("eurostat", "prc_hicp_iw") }
  } else if (!is.null(x$table)) src_add("statfin", sub("/.*", "", x$table))   # splice-osat
  for (k in setdiff(names(x), "pick")) if (is.list(x[[k]])) src_walk(x[[k]])
  if (is.null(names(x))) for (v in x) src_walk(v)
}
for (s in Filter(function(s) !isFALSE(s$enabled), cfg$series)) src_walk(s)
sources_out <- lapply(intersect(names(SRC_NAMES), names(src_used)), function(p)
  list(name = SRC_NAMES[[p]]$.n, items = I(intersect(unique(unlist(SRC_NAMES[[p]][names(SRC_NAMES[[p]]) != ".n"])), src_used[[p]]))))   # jarjestys SRC_NAMES:n mukaan
# lahdelinkit sarjoittain: sivulla kuvion lahderivin nimet vievat tilaston sivulle tai tietokantaan
LNK_BASE <- list(bof = "https://www.suomenpankki.fi/fi/tilastot/", wb = "https://www.worldbank.org/en/research/commodity-markets",
  stoxx = "https://www.stoxx.com/", vk = "https://www.tutkihallintoa.fi/", kt = "https://www.tutkihallintoa.fi/", lam = "https://www.digitraffic.fi/tieliikenne/", rail = "https://www.digitraffic.fi/rautatieliikenne/", gtrends = "https://trends.google.com/trends/explore?geo=FI",
  ameco = "https://economy-finance.ec.europa.eu/economic-research-and-databases/economic-databases/ameco-database_en",
  vero = "https://vero2.stat.fi/PXWeb/pxweb/fi/Vero/")
lnk_stf <- function(t) paste0("https://stat.fi/tilasto/", sub("/.*", "", t))
lnk_est <- function(ds) paste0("https://ec.europa.eu/eurostat/databrowser/view/", ds, "/default/table")
lnk_acc <- list()
lnk_add <- function(p, u) if (!is.null(u) && length(u) && nzchar(u)) lnk_acc[[length(lnk_acc) + 1]] <<- c(p, u)
lnk_ser <- setNames(cfg$series, vapply(cfg$series, function(s) s$id, ""))
lnk_seen <- character()
lnk_walk <- function(x) {
  if (is.character(x)) { for (id in intersect(x, names(lnk_ser))) if (!(id %in% lnk_seen)) { lnk_seen <<- c(lnk_seen, id); lnk_walk(lnk_ser[[id]]) }; return() }   # johdettu sarja: osasarjojen lahteet
  if (!is.list(x)) return()
  sc <- x$source
  if (!is.null(sc)) {
    if (sc == "statfin" && !is.null(x$px_base)) lnk_add("vero", LNK_BASE$vero)
    else if (sc == "statfin" || (sc == "splice" && !is.null(x$table))) lnk_add("statfin", lnk_stf(x$table))
    else if (sc %in% c("jt_decomp", "jk_decomp")) lnk_add("statfin", lnk_stf("jtume"))
    else if (sc == "tel_ret") lnk_add("statfin", lnk_stf("rtp"))
    else if (sc %in% c("ntp_ctrb", "hhi_ctrb", "gdp_np")) lnk_add("statfin", lnk_stf("ntp"))
    else if (sc == "khi_ctrb") lnk_add("statfin", lnk_stf("khi"))
    else if (sc == "eurostat") lnk_add("eurostat", lnk_est(x$ds))
    else if (sc == "hicp_ctrb") lnk_add("eurostat", lnk_est("prc_hicp_minr"))
    else if (sc == "ecb") lnk_add("ecb", paste0("https://data.ecb.europa.eu/data/datasets/", x$flow))
    else if (sc == "fred") lnk_add("fred", paste0("https://fred.stlouisfed.org/series/", x$fred_id))
    else if (sc == "xlsx" && !is.null(x$url)) lnk_add("xlsx", sub("^(https?://[^/]+/).*$", "\\1", x$url))
    else if (sc %in% names(LNK_BASE)) lnk_add(sc, LNK_BASE[[sc]])
  } else if (!is.null(x$table)) lnk_add("statfin", lnk_stf(x$table))
  for (k in setdiff(names(x), c("pick", "id", "label", "source"))) lnk_walk(x[[k]])
  if (is.null(names(x))) for (v in x) lnk_walk(v)
}
src_links <- list()
for (s in Filter(function(s) !isFALSE(s$enabled), cfg$series)) { lnk_acc <- list(); lnk_seen <- s$id; lnk_walk(s)
  if (length(lnk_acc)) src_links[[s$id]] <- unique(lnk_acc) }

out <- list(
  meta = list(
    generated = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    stale = STALE,
    method = paste0("Suhdannetilanne: kunkin sarjan taso on kohinasuodatetun sarjan (HP-suodin, λ = ", LAMBDA_S[["M"]],
                    " kuukausisarjoille, ", LAMBDA_S[["Q"]], " neljännessarjoille) poikkeama pitkän aikavälin HP-trendistä (λ = ",
                    format(LAMBDA[["M"]], big.mark = " "), " kuukausisarjoille, ", format(LAMBDA[["Q"]], big.mark = " "),
                    " neljännessarjoille), volyymeille log-muodossa, standardoitu vuodesta ", Z_FROM, " alkaen. ",
                    "Ennen suodatusta sarjoja jatketaan vuoden AR-ennusteella päätepisteongelman lieventämiseksi (Kaiser ja Maravall 1999). ",
                    "Muutos on tason muutos edellisestä jaksosta jaettuna sen keskihajonnalla. Sarjoissa, joilla ei ole kasvutrendiä (saldoluvut, ",
                    "käyttöaste, työllisyys- ja työttömyysaste), muutos lasketaan kohinasuodatetun sarjan omasta muutoksesta, jotta trendin ",
                    "liike ei näy muutoksena. Käännetyissä sarjoissa ",
                    "(työttömyysaste, lomautetut, konkurssit) etumerkki on vaihdettu, joten suurempi arvo tarkoittaa parempaa tilannetta. Majoitus- ja ravitsemuspalvelujen ",
                    "myynti on deflatoitu alan kuluttajahintaindeksillä, koska Eurostat ei julkaise Suomelle volyymisarjaa."),
    growth = paste0("Reaalitalous: q/q kausitasoitetusta sarjasta, v/v työpäiväkorjatusta (tilinpito) tai alkuperäisestä sarjasta ",
                    "(inflaatio, asuntohinnat, ansiot, työttömät), kuten virallisissa tilastoissa. Taulukon värin voimakkuus on muutos ",
                    "suhteessa sarjan keskihajontaan vuodesta 2015 ilman vuosia 2020–2021. Kontribuutiot on laskettu edellisen vuoden ",
                    "hinnoin, jolloin osat summautuvat kasvuun; erotus näkyy viivoitettuna jäännöksenä. Rahoitusjäämät ja vaihtotase ovat ",
                    "neljän neljänneksen summia suhteessa saman jakson BKT:hen. Kuukausisarjat näytetään neljänneksen keskiarvoina. ",
                    "Tilastokeskuksen vuokraindeksi on ketjutettu perusvuoden vaihdon (2025) yli päällekkäisen vuoden keskiarvolla. ",
                    "Avoimien työpaikkojen aste on avoimet työpaikat / (avoimet + työlliset), työn tuottavuus BKT:n volyymi tehtyä työtuntia kohden ",
                    "ja vaihtosuhde vientihintojen ja tuontihintojen suhde. Asuntojen hinnat suhteutetaan kotitalouksien käytettävissä oleviin tuloihin ",
                    "asukasta kohden ja vapaarahoitteisiin vuokriin. Kotitalouksien reaalitulon osatekijöissä palkansaajakorvaukset on jaettu ",
                    "palkansaajien tehtyihin työtunteihin ja keskiansioon työtuntia kohden; hinta on yksityisen kulutuksen deflaattori. ",
                    "BKT:n hintaosuus on nimellisen ja volyymin vuosimuutoksen erotus. Sarjat, joille ei julkaista ",
                    "kausitasoitettua versiota, on kausitasoitettu STL-menetelmällä."),
    charts = paste0("Rahoitusmarkkinat: taulukoissa päivä- tai kuukausiarvot, kuvioissa kuukausiarvot ",
                    "(kuukausikeskiarvo tai kuun viimeinen havainto, ks. kuvion huomautus). ",
                    "Riskilisä on Suomen ja Saksan 10 vuoden korkojen ero."),
    caveat = paste0("Trendisuotimen loppupisteet tarkentuvat uuden datan myötä, ",
                    "joten viimeisimmät pisteet voivat siirtyä."),
    composite = paste0("Kokonaisindikaattori: sarjojen tasojen keskiarvo. Uusimmille kuukausille lasketaan ennakkoluku, kun vähintään 10 sarjaa 18:sta on julkaistu, käytännössä kyselyt ja työmarkkinatilastot. Puuttuvan sarjan oletetaan jatkavan viimeistä muutostaan vaimennettuna, ja luku tarkentuu, kun loput sarjat julkaistaan. Takautuvassa testissä (2016–3/2026) ennakon suhdannevaihe oli sama kuin saman kuukauden täydellisessä luvussa 93 prosentissa kuukausista. BKT ei ole mukana keskiarvossa. Käyttöaste, konkurssit ja tavaravienti näkyvät taulukossa, mutta eivät ole mukana keskiarvossa; tavaravienti julkaistaan muita myöhemmin.", VALID_TXT),
    sources = sources_out, links = src_links, fred_api = FRED_API_OK),
  sets = sets_out)

# ---------------------------------------------------------------------
# Tarkistukset: vanhentuneet sarjat ja valimuistin varaan jaaneet haut.
# STRICT=1 (esim. GitHub Actions) -> virhekoodi, jos huomioita on.
# ---------------------------------------------------------------------
for (st in sets_out) {
  lag_max <- if (st$freq == "M") 4 else 2
  end_i <- per_idx(st$periods[if (is.null(st$pmain)) length(st$periods) else st$pmain], st$freq)   # pmain: taulukon viimeinen jakso, ei kuvioiden jatkettu akseli
  lasts <- c(lapply(st$indicators, function(x) list(id = x$id, last = x$last)),
             lapply(st$series, function(x) list(id = x$id, last = x$last)))
  qm <- vapply(Filter(function(s) isTRUE(s$q_to_m), cfg$series), function(s) s$id, "")   # neljannessarja kuukausinakymassa: julkaisuviive pidempi
  for (x in lasts) if (!is.null(x$last) && length(x$last) && end_i - per_idx(x$last, st$freq) > lag_max + if (x$id %in% qm) 3 else 0)
    CHECKS <- c(CHECKS, sprintf("%s/%s: viimeisin havainto %s", st$id, x$id, x$last))
}
if (length(STALE)) message("Valimuistista (tilapainen katko): ", paste(STALE, collapse = ", "))
if (length(STALE_OLD)) CHECKS <- c(CHECKS, paste0("valimuisti yli ", STALE_DAYS, " pv vanha: ", paste(STALE_OLD, collapse = ", ")))
# ---------------------------------------------------------------------
# Eurooppa-kartta (series.json: eu): Eurostatin vertailusarjat kaikille maille, yksi kysely aineistoa kohden.
# Karttapohja data/eu_kartta.json (GISCO, yksinkertaistettu). Epaonnistunut haku: edellinen onnistunut valimuistista.
# ---------------------------------------------------------------------
fetch_eu <- function(ec) {
  lapply(ec$ind, function(d) {
    since <- if (d$freq == "Q") paste0(ec$from, "-Q1") else paste0(ec$from, "-01")
    qs <- paste(c(sprintf("%s=%s", names(d$pick), unlist(d$pick)), paste0("geo=", unlist(ec$geos)),
                  paste0("sinceTimePeriod=", since)), collapse = "&")
    js <- fromJSON(get_text(paste0(EUROSTAT, d$ds, "?format=JSON&lang=EN&", qs)), simplifyVector = FALSE)
    for (k in setdiff(names(js$dimension), c("time", "geo")))
      if (length(js$dimension[[k]]$category$index) > 1) stop("Eurostat ", d$ds, ": dimensio '", k, "' valitsematta")
    ti <- unlist(js$dimension$time$category$index); gi <- unlist(js$dimension$geo$category$index)
    tc <- names(ti)[order(ti)]; nt <- length(ti)
    v <- lapply(setNames(names(gi), names(gi)), function(g) vapply(seq_len(nt) - 1, function(t) {
      x <- js$value[[as.character(gi[[g]] * nt + ti[[tc[t + 1]]])]]; if (is.null(x)) NA_real_ else round(as.numeric(x), 1) }, 0))
    v <- Filter(function(x) any(!is.na(x)), v)
    if (length(v) < 20) stop("Eurostat ", d$ds, ": vain ", length(v), " maata")
    c(d[intersect(c("id", "label", "unit", "freq", "dir", "mid", "grp"), names(d))], list(ds = d$ds, upd = substr(js$updated, 1, 10), t = tc, v = v))
  })
}
if (!is.null(cfg$eu)) {
  ef <- file.path(CACHE_DIR, "eu.json")
  eu_ind <- tryCatch({ r <- fetch_eu(cfg$eu); dir.create(CACHE_DIR, showWarnings = FALSE)
                       writeLines(toJSON(r, auto_unbox = TRUE, digits = NA, na = "null", null = "null"), ef); r },
    error = function(e) { CHECKS <<- c(CHECKS, paste("eu:", conditionMessage(e)))
                          if (file.exists(ef)) fromJSON(ef, simplifyVector = FALSE) else NULL })
  if (!is.null(eu_ind)) out$eu <- list(ind = eu_ind, map = fromJSON("data/eu_kartta.json", simplifyVector = FALSE))
}
# Maiden suhdannetilanne (series.json: eu$phase): sama menetelma kuin Suomen kokonaisindikaattorissa (clock_series, tasojen
# keskiarvo, ennakkoluku kun >= 75 % sarjoista), kevyempi sarjajoukko: komission luottamuskyselyt ja Eurostatin kuukausisarjat.
# Sarja jaa maalta pois, jos se alkaa myohemmin kuin 5 vuotta ennen standardointi-ikkunaa. Tarkistettu 12/2026: Suomen tason
# korrelaatio viralliseen kokonaisindikaattoriin 0,97, muutoksen 0,93, sama vaihe 88 % kuukausista 2010-2026.
eu_phase <- function(ec) {
  pc <- ec$phase; geos <- unlist(ec$geos)
  raw <- lapply(pc$ind, function(d) {
    qs <- paste(c(sprintf("%s=%s", names(d$pick), unlist(d$pick)), paste0("geo=", geos), paste0("sinceTimePeriod=", pc$from)), collapse = "&")
    js <- fromJSON(get_text(paste0(EUROSTAT, d$ds, "?format=JSON&lang=EN&", qs)), simplifyVector = FALSE)
    for (k in setdiff(names(js$dimension), c("time", "geo")))
      if (length(js$dimension[[k]]$category$index) > 1) stop("Eurostat ", d$ds, ": dimensio '", k, "' valitsematta")
    ti <- unlist(js$dimension$time$category$index); gi <- unlist(js$dimension$geo$category$index); tc <- names(ti)[order(ti)]; nt <- length(ti)
    lapply(setNames(names(gi), names(gi)), function(g) data.frame(date = tc, value = vapply(seq_len(nt) - 1, function(t) {
      x <- js$value[[as.character(gi[[g]] * nt + ti[[tc[t + 1]]])]]; if (is.null(x)) NA_real_ else as.numeric(x) }, 0))) })
  months <- sort(unique(unlist(lapply(raw, function(r) unlist(lapply(r, function(d) d$date[!is.na(d$value)]))))))
  prep <- function(d) { if (is.null(d)) return(NULL); ok <- which(!is.na(d$value)); if (length(ok) < 60) return(NULL)
    d <- d[min(ok):max(ok), ]; if (anyNA(d$value)) d$value <- approx(seq_len(nrow(d)), d$value, seq_len(nrow(d)))$y   # sisaiset aukot
    if (as.integer(substr(d$date[1], 1, 4)) > Z_FROM - 5) NULL else d }
  show <- which(as.integer(substr(months, 1, 4)) >= pc$show); res <- list()
  for (g in geos) {
    L <- sapply(seq_along(pc$ind), function(k) { d <- prep(raw[[k]][[g]]); v <- rep(NA_real_, length(months)); if (is.null(d)) return(v)
      cs <- clock_series(d, list(kind = pc$ind[[k]]$kind, invert = isTRUE(pc$ind[[k]]$invert)), "M"); v[match(cs$date, months)] <- cs$level; v })
    colnames(L) <- vapply(pc$ind, function(d) d$id, ""); L <- L[, colSums(!is.na(L)) > 0, drop = FALSE]
    if (ncol(L) < 5) next                                              # liian vahan sarjoja (esim. ei luottamuskyselyja)
    full <- rowMeans(L); if (all(is.na(full))) next; i_full <- max(which(!is.na(full))); lv <- full
    Lf <- L; for (j in seq_len(ncol(L))) { k <- max(which(!is.na(L[, j]))); if (k < nrow(L)) Lf[(k + 1):nrow(L), j] <- L[k, j] }
    for (i in seq_len(nrow(L))[-seq_len(i_full)]) { if (sum(!is.na(L[i, ])) / ncol(L) < 0.75) break; lv[i] <- mean(Lf[i, ]) }
    ch <- c(NA, diff(lv)) / sd(c(NA, diff(full)), na.rm = TRUE)
    last <- lapply(setNames(colnames(L), colnames(L)), function(k) { i <- max(which(!is.na(L[, k]))); list(p = months[i], l = round(L[i, k], 2)) })
    res[[g]] <- list(l = round(lv[show], 2), c = round(ch[show], 2), n = ncol(L), comp = last)
  }
  if (length(res) < 20) stop("eu-suhdanne: vain ", length(res), " maata")
  list(t = months[show], labels = lapply(setNames(pc$ind, vapply(pc$ind, function(d) d$id, "")), function(d) d$label),
       ds = unique(vapply(pc$ind, function(d) d$ds, "")), v = res)
}
if (!is.null(out$eu) && !is.null(cfg$eu$phase)) {
  pf <- file.path(CACHE_DIR, "eu_phase.json")
  out$eu$phase <- tryCatch({ r <- eu_phase(cfg$eu); writeLines(toJSON(r, auto_unbox = TRUE, digits = NA, na = "null", null = "null"), pf); r },
    error = function(e) { CHECKS <<- c(CHECKS, paste("eu-suhdanne:", conditionMessage(e)))
                          if (file.exists(pf)) fromJSON(pf, simplifyVector = FALSE) else NULL })
}

CHECKS <- unique(CHECKS)
if (length(CHECKS)) message("TARKISTUS: ", length(CHECKS), " huomiota\n  ", paste(CHECKS, collapse = "\n  ")) else message("TARKISTUS: ok")
out$meta$checks <- CHECKS

# ---------------------------------------------------------------------
# Loki: uudet havainnot ja vaihemuutokset verrattuna edelliseen ajoon (tila valimuistissa).
# Tulevat julkaisut: Tilastokeskuksen julkaisukalenteri, rajattuna sivun kayttamiin tilastoihin.
# ---------------------------------------------------------------------
src_of <- function(s) { keep <- src_used; src_used <<- list(); src_walk(s); r <- src_used; src_used <<- keep
  if (!length(r)) return(NA_character_); p <- names(r)[1]; paste0(SRC_NAMES[[p]]$.n, ": ", sub(" ©.*$", "", r[[p]][1])) }   # tekijanoikeusmerkinta vain Lahteet-sivulle
# suhdannenakyman sarjoille lahteen nimi aikasarjakuvion alaviitteeseen
for (si in seq_along(out$sets)) for (j in seq_along(out$sets[[si]]$indicators)) {
  s0 <- tryCatch(ser_cfg(out$sets[[si]]$indicators[[j]]$id), error = function(e) NULL)
  if (!is.null(s0)) { sn <- src_of(s0); if (!is.na(sn)) out$sets[[si]]$indicators[[j]]$src <- sub(":.*$", "", sn) } }
quad_of <- function(l, c) if (is.na(l) || is.na(c)) NA_character_ else if (l >= 0) (if (c >= 0) "up" else "turn") else (if (c < 0) "down" else "rec")
base_id <- function(id) sub("_(qq|yy)$", "", sub("^h_", "", id))
fmt_per <- function(p, q = FALSE) if (grepl("-Q", p)) paste0("Q", substr(p, 7, 7), "/", substr(p, 1, 4)) else if (q) paste0("Q", as.integer(substr(p, 6, 7)) %/% 3, "/", substr(p, 1, 4)) else paste0(as.integer(substr(p, 6, 7)), "/", substr(p, 1, 4))
txt_md5 <- function(x) { f <- tempfile(); on.exit(unlink(f)); writeLines(x, f); unname(tools::md5sum(f)) }
log_state <- list()
for (st in sets_out) {
  for (x in c(lapply(st$indicators, function(x) c(x, list(clock = TRUE))), st$series, lapply(st$mseries, function(x) c(x, list(mon = TRUE))))) {
    if (is.null(x$last) || !length(x$last) || is.na(x$last)) next
    s <- tryCatch(ser_cfg(base_id(x$id)), error = function(e) NULL); if (is.null(s) || isTRUE(s$tile)) next
    k <- paste(st$id, base_id(x$id), sep = "/"); if (!is.null(log_state[[k]])) next
    q <- NA_character_; if (isTRUE(x$clock)) { i <- match(x$last, st$periods); if (!is.na(i)) q <- quad_of(x$level[i], x$change[i]) }
    v <- if (!is.null(x$values)) x$values else x$raw; pm <- (if (isTRUE(x$mon)) st$mperiods else st$periods)[!is.na(v)]   # neljannessarja kuukausiakselilla: Q-merkinta
    qo <- st$freq == "M" && length(pm) > 0 && all(as.integer(substr(pm, 6, 7)) %% 3 == 0)
    vv <- round(as.numeric(v[!is.na(v)]), 3)
    # tarkistus: sarjan viimeinen havainto on mukana julkaistavassa datassa
    if (!isTRUE(x$clock) && length(pm) && !identical(pm[length(pm)], x$last) && !identical(sub("-Q", "", pm[length(pm)]), x$last))
      CHECKS <- c(CHECKS, sprintf("viimeinen havainto puuttuu kuviosta: %s/%s (sarja %s, kuvio %s)", st$id, x$id, x$last, pm[length(pm)]))
    log_state[[k]] <- list(last = x$last, src = src_of(s), label = s$label, set = st$label, q = q, qo = qo, id = base_id(x$id), h = txt_md5(paste(vv, collapse = " ")))
  }
}
LOG_STATE <- file.path(CACHE_DIR, "loki_tila.json"); LOG_FILE <- file.path(CACHE_DIR, "loki.json")
prev <- if (file.exists(LOG_STATE)) tryCatch(fromJSON(LOG_STATE, simplifyVector = FALSE), error = function(e) NULL) else NULL
log <- if (file.exists(LOG_FILE)) tryCatch(fromJSON(LOG_FILE, simplifyVector = FALSE), error = function(e) list()) else list()
today <- format(Sys.time(), "%Y-%m-%d", tz = "Europe/Helsinki")
if (!is.null(prev)) {
  upd <- list(); ph <- list()
  for (k in names(log_state)) { a <- log_state[[k]]; b <- prev[[k]]; if (is.null(b)) next
    if (!is.na(a$src) && a$last > b$last) { uk <- paste(a$set, a$src, sep = "|"); u <- upd[[uk]]   # valilehdittain
      if (is.null(u) || a$last > u$last) upd[[uk]] <- list(set = a$set, src = a$src, last = a$last, period = fmt_per(a$last, isTRUE(a$qo)), id = a$id) }
    qb <- if (is.null(b$q)) NA_character_ else b$q
    if (!is.na(a$q) && !is.na(qb) && a$q != qb) ph[[length(ph) + 1]] <- list(label = a$label, set = a$set, from = qb, to = a$q, id = a$id) }
  if (length(upd) || length(ph)) {
    e <- if (length(log) && identical(log[[1]]$date, today)) log[[1]] else list(date = today, upd = list(), phase = list())
    old <- Filter(function(u) !(paste(u$set, u$src, sep = "|") %in% names(upd)), e$upd)
    e$upd <- c(unname(upd), old); e$phase <- c(ph, Filter(function(p) !any(vapply(ph, function(q) identical(q$label, p$label) && identical(q$set, p$set), TRUE)), e$phase))
    if (length(log) && identical(log[[1]]$date, today)) log[[1]] <- e else log <- c(list(e), log)
  }
}
# kasin lisatyt rivit: sarja tuli mukaan vasta julkaisupaivana, joten edellista tilaa ei ollut vertailuun
# (28.12.2026: välimuisti ei tallentunut 28.-30.12., joten kuluttajien luottamus kirjautui joka ajossa uutena; arkiston mukaan se tuli 28.12.)
# lähteen nimi vaihtui 30.12.2026 samaksi kuin julkaisukalenterissa
log <- lapply(log, function(e) { e$upd <- lapply(e$upd, function(u) { u$src <- sub("kuluttajabarometri", "kuluttajien luottamus", u$src, fixed = TRUE); u }); e })
for (sd in list(list(date = "2026-11-13", key = "bkt/x_khi_m"), list(date = "2026-12-28", key = "suhdanne/kul_luot", last = "2026-12"), list(date = "2026-12-28", key = "bkt/x_ie_kul", last = "2026-Q4"))) {
  a <- log_state[[sd$key]]; if (is.null(a) || is.na(a$src)) next
  if (!is.null(sd$last)) { if (!identical(a$last, sd$last)) next
    for (i in seq_along(log)) if (log[[i]]$date > sd$date) {                  # sama havainto myöhemmällä päivällä: siirretään oikealle päivälle
      log[[i]]$upd <- Filter(function(u) !(identical(u$set, a$set) && identical(u$src, a$src) && identical(u$last, a$last)), log[[i]]$upd)
      log[[i]]$phase <- Filter(function(p) !(identical(p$set, a$set) && identical(p$label, a$label)), log[[i]]$phase) }
    log <- Filter(function(e) length(e$upd) || length(e$phase), log) }
  if (any(vapply(log, function(e) any(vapply(e$upd, function(u) identical(u$set, a$set) && identical(u$src, a$src) && identical(u$last, a$last), TRUE)), TRUE))) next
  u <- list(set = a$set, src = a$src, last = a$last, period = fmt_per(a$last, isTRUE(a$qo)), id = a$id)
  i <- which(vapply(log, function(e) identical(e$date, sd$date), TRUE))
  if (length(i)) log[[i[1]]]$upd <- c(list(u), log[[i[1]]]$upd) else {
    log <- c(log, list(list(date = sd$date, upd = list(u), phase = list())))
    log <- log[order(vapply(log, function(e) e$date, ""), decreasing = TRUE)] }
}
log <- Filter(function(e) as.Date(e$date) >= as.Date(today) - 60, log)
for (i in seq_along(log)) log[[i]]$upd <- lapply(log[[i]]$upd, function(u) { u$src <- sub(" ©.*$", "", u$src); u })   # vanhat rivit, joissa merkinta oli nimessa
# sarjan tunnus lokiriveille (sivulla rivin klikkaus vie kuvioon); vanhoille riveille haetaan lahteen tai nimen perusteella
id_by <- function(set, f) { h <- Filter(function(a) identical(a$set, set) && f(a), log_state); if (length(h)) h[[1]]$id else NULL }
for (i in seq_along(log)) {
  log[[i]]$upd <- lapply(log[[i]]$upd, function(u) { if (is.null(u[["id"]])) u[["id"]] <- id_by(u$set, function(a) identical(a$src, u$src)); u })
  log[[i]]$phase <- lapply(log[[i]]$phase, function(p) { if (is.null(p[["id"]])) p[["id"]] <- id_by(p$set, function(a) identical(a$label, p$label)); p })
}
# since: paiva, jolloin sarjan viimeisin havainto ilmestyi (sivun "paivittynyt"-merkki); ensimmaisella kerralla lokista
# revisiopäivien alkutila arkistosta 15.11.-30.12.2026; käytetään vain, kun edellisessä tilassa ei ole vielä tarkistetta (h)
REV0 <- tryCatch(fromJSON("data/revisiot_alku.json", simplifyVector = FALSE), error = function(e) list())
for (k in names(log_state)) {
  a <- log_state[[k]]; b <- if (is.null(prev)) NULL else prev[[k]]
  ld <- NA_character_; if (!is.null(b) && a$last > b$last) for (e in log) if (any(vapply(e$upd, function(u) identical(u$src, a$src) && identical(u$set, a$set) && identical(u$last, a$last), TRUE))) { ld <- e$date; break }
  sn <- if (!is.null(b) && a$last > b$last) (if (is.na(ld)) today else ld) else if (!is.null(b) && !is.null(b$since)) b$since else NA_character_
  if (is.na(sn)) for (e in log) { hit <- any(vapply(e$upd, function(u) identical(u$src, a$src) && identical(u$set, a$set) && identical(u$last, a$last), TRUE))
    if (hit) { sn <- e$date; break } }
  log_state[[k]]$since <- sn
  # rev: päivä, jona vanhat arvot muuttuivat ilman uutta havaintoa. Lähteen updated-aika ei kelpaa: StatFinin taulukko ladataan jo päiviä ennen julkaisua
  rv <- if (is.null(b)) NULL else if (is.null(b$h)) REV0[[k]] else if (a$last > b$last) NULL else if (!identical(a$h, b$h)) today else b$rev
  if (!is.null(rv) && (is.na(sn) || rv > sn)) log_state[[k]]$rev <- rv
}
out$meta$rev <- lapply(Filter(function(a) !is.null(a$rev), log_state), function(a) a$rev)
out$meta$seen <- lapply(Filter(function(a) !is.na(a$since), log_state), function(a) a$since)
# Julkaisutahti: huomio, jos lahteesta ei ole tullut uutta havaintoa noin 1,5 kertaa tavallista valia pidempaan
# (kuukausisarja 55 pv, neljannessarja 147 pv havainnon ilmestymisesta). Jos ilmestymispaiva ei ole tiedossa, verrataan
# havaintojakson loppuun (kuukausi 105 pv, neljannes 191 pv, vuosi 565 pv). Kalibroitu 29.11.2026: ei huomioita.
per_end <- function(p) { if (grepl("^\\d{4}-Q\\d$", p)) { y <- as.integer(substr(p, 1, 4)); m <- 3L * as.integer(substr(p, 7, 7)) }
  else if (grepl("^\\d{4}-\\d{2}$", p)) { y <- as.integer(substr(p, 1, 4)); m <- as.integer(substr(p, 6, 7)) }
  else if (grepl("^\\d{4}$", p)) { y <- as.integer(p); m <- 12L } else return(NA)
  seq(as.Date(sprintf("%d-%02d-01", y, m)), by = "month", length.out = 2)[2] - 1 }
OVERDUE <- list()
for (k in names(log_state)) { a <- log_state[[k]]; if (is.na(a$src)) next
  pe <- per_end(a$last); if (is.na(pe)) next
  step <- if (grepl("-Q", a$last) || isTRUE(a$qo)) 91 else if (nchar(a$last) == 4) 365 else 30
  d0 <- as.Date(today)
  late <- if (!is.na(a$since)) as.numeric(d0 - as.Date(a$since)) > 1.5 * step + 10
          else as.numeric(d0 - pe) > step + c(`30` = 75, `91` = 100, `365` = 200)[[as.character(step)]]
  if (!late) next
  g <- paste(a$set, a$src, sep = "|"); o <- OVERDUE[[g]]
  if (is.null(o) || a$last > o$last) OVERDUE[[g]] <- list(set = a$set, src = a$src, last = a$last, since = a$since, n = (if (is.null(o)) 0 else o$n) + 1, step = step)
  else OVERDUE[[g]]$n <- o$n + 1 }
for (o in OVERDUE) CHECKS <- c(CHECKS, sprintf("julkaisutahti: %s / %s: viimeisin havainto %s%s, sarjoja %d (tavallisesti uusi havainto n. %d pv välein)",
  o$set, o$src, if (nchar(o$last) == 4) o$last else fmt_per(o$last, o$step == 91 && !grepl("-Q", o$last)), if (is.na(o$since)) "" else sprintf(", ilmestyi %s", format(as.Date(o$since), "%d.%m.%Y")), o$n, o$step))
CHECKS <- unique(CHECKS); out$meta$checks <- CHECKS
upd_walk <- function(x) { if (!is.list(x)) return(character()); r <- character()
  if (identical(x$source, "statfin") && !is.null(x$table)) r <- c(r, SRC_TUPD[[paste0("px:", px_base_of(x), x$table)]])
  if (identical(x$source, "eurostat") && !is.null(x$ds) && grepl("^ei_bs", x$ds)) r <- c(r, SRC_TUPD[[paste0("es:", x$ds)]])   # paivitysaika koskee koko aineistoa: vain luottamusindikaattorit, joissa kaikki maat julkaistaan samana paivana
  for (y in x) if (is.list(y)) r <- c(r, upd_walk(y)); r[!is.na(r)] }
out$meta$srcupd <- Filter(Negate(is.null), lapply(Filter(function(a) is.na(a$since), log_state), function(a) {
  s <- tryCatch(ser_cfg(a$id), error = function(e) NULL); r <- if (is.null(s)) character() else upd_walk(s); if (length(r)) max(r) else NULL }))
dir.create(CACHE_DIR, showWarnings = FALSE)
writeLines(toJSON(log_state, auto_unbox = TRUE, na = "null", null = "null"), LOG_STATE)
writeLines(toJSON(log, auto_unbox = TRUE, na = "null", null = "null"), LOG_FILE)
out$meta$log <- log

tk_tabs <- function(x) { if (!is.list(x)) return(character(0)); r <- character(0)
  if (!is.null(x$table) && is.null(x$px_base) && is.character(x$table)) r <- sub("/.*", "", x$table)
  c(r, unlist(lapply(x, tk_tabs))) }
tk_progs <- unique(unlist(lapply(Filter(function(s) !isFALSE(s$enabled), cfg$series), tk_tabs)))
out$meta$upcoming <- tryCatch({
  u <- paste0("https://api.stat.fi/content/calendar?startDate=", format(Sys.time(), "%Y-%m-%dT00:00:00"),
              "&endDate=", format(Sys.Date() + 35, "%Y-%m-%dT23:59:59"), "&start=0&rows=500&lang=fi")
  x <- fromJSON(get_text(u), simplifyVector = FALSE)$calendarPublications
  x <- Filter(function(r) !isTRUE(r$cancelledPublication) && !isTRUE(r$published) &&
                any(vapply(r$statisticalPrograms, function(p) isTRUE(p$statisticalProgramId %in% tk_progs), TRUE)), x)
  x <- lapply(x, function(r) list(date = r$plannedReleaseDate, title = trimws(r$workingTitle),
                              url = paste0("https://stat.fi/tilasto/", r$statisticalPrograms[[1]]$statisticalProgramSlug)))
  # sama tilasto samana päivänä vain kerran: ensisijaisesti nimi, jossa on kuukausi tai neljännes, sitten lyhyin
  ky <- vapply(x, function(r) paste(substr(r$date, 1, 10), r$url), ""); jk <- vapply(x, function(r) grepl("kuu\\b|neljännes", r$title), TRUE)
  o <- order(ky, !jk, nchar(vapply(x, function(r) r$title, ""))); x[sort(o[!duplicated(ky[o])])]
}, error = function(e) { message("  VAROITUS julkaisukalenteri: ", conditionMessage(e)); list() })
# Euroopan komission yritys- ja kuluttajabarometrit (EK:n luottamusindikaattorit Eurostatin kautta), klo 11 Brysselin aikaa.
# Lahde: komission julkaisukalenteri (Publication dates 2026.pdf ja 2027.pdf); paivitettava vuosittain, tarkistus muistuttaa.
BCS_DATES <- c("2026-01-29", "2026-02-26", "2026-03-30", "2026-04-29", "2026-05-28", "2026-06-29", "2026-07-30", "2026-08-28",
               "2026-09-29", "2026-10-29", "2026-11-27", "2027-01-07",
               "2027-01-28", "2027-02-25", "2027-03-30", "2027-04-29", "2027-05-28", "2027-06-29", "2027-07-29", "2027-08-30",
               "2027-09-29", "2027-10-28", "2027-11-29", "2028-01-06")
KK_NIMI <- c("tammikuu", "helmikuu", "maaliskuu", "huhtikuu", "toukokuu", "kesäkuu", "heinäkuu", "elokuu", "syyskuu", "lokakuu", "marraskuu", "joulukuu")
bcs_up <- Filter(function(d) d >= Sys.Date() && d <= Sys.Date() + 35, as.Date(BCS_DATES))
out$meta$upcoming <- c(out$meta$upcoming, lapply(bcs_up, function(d) {
  m <- if (format(d, "%m") == "01" && format(d, "%d") < "15") 12 else as.integer(format(d, "%m"))   # joulukuun tulokset tammikuussa
  list(date = format(as.POSIXct(paste(d, "11:00"), tz = "Europe/Brussels"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
       title = paste0("Luottamusindikaattorit (EK, Euroopan komissio), ", KK_NIMI[m]),
       url = "https://economy-finance.ec.europa.eu/economic-forecast-and-surveys/business-and-consumer-surveys_en") }))
if (length(out$meta$upcoming)) out$meta$upcoming <- out$meta$upcoming[order(vapply(out$meta$upcoming, function(r) r$date, ""))]
if (max(as.Date(BCS_DATES)) < Sys.Date() + 20) { CHECKS <- c(CHECKS, "BCS_DATES: päivitä komission julkaisukalenteri (pipeline.R)"); out$meta$checks <- CHECKS }

# Revisiot kasvutaulukkoon ja neljännestaulukoihin (qtable, ei kuukausitaulukoita): verrataan edelliseen ajoon (paikallinen clock.json tai julkaistu sivu). Kun rivin sarjaan (_qq/_yy)
# tulee uusi jakso, edellisen ajon arvot viimeisilta 8 jaksolta tallennetaan pohjaksi (rev); muuten pohja siirtyy ajosta toiseen.
# Sivu nayttaa revision = nykyinen arvo - pohja samalla jaksolla. Ei ulkoisia hakuja (paitsi edellinen tila verkosta CI:ssa).
PREV_URL <- Sys.getenv("PREV_URL", "https://suhdannetilanne.fi/clock.json")
prev <- tryCatch(if (file.exists(OUT_PATH)) fromJSON(OUT_PATH, simplifyVector = FALSE) else fromJSON(get_text(PREV_URL), simplifyVector = FALSE),
                 error = function(e) { message("  VAROITUS revisiot: edellistä tilaa ei saatu (", conditionMessage(e), ")"); NULL })
if (!is.null(prev)) {
  dir.create(CACHE_DIR, showWarnings = FALSE); writeLines(toJSON(prev, auto_unbox = TRUE, null = "null", digits = NA), file.path(CACHE_DIR, "clock_ed.json"))
  nrev <- 0
  # Kertaluonteinen pohja neljännestaulukolle: revisiot alkoivat vasta julkaisun 17.12.2026 jälkeen, joten sen muutokset lasketaan
  # arkiston tilasta 16.12.2026. Käytetään vain, jos sarjalla ei vielä ole pohjaa; poistetaan, kun taulukkoon on tullut uusi jakso.
  SEED <- NULL; seed_set <- function(id) {
    if (Sys.Date() > as.Date("2026-12-31")) return(NULL)
    if (is.null(SEED)) SEED <<- tryCatch(local({ con <- gzcon(url("https://raw.githubusercontent.com/spesola/suhdannetilanne/arkisto/2026/2026-12-16.json.gz")); on.exit(close(con))
      fromJSON(paste(readLines(con, encoding = "UTF-8", warn = FALSE), collapse = ""), simplifyVector = FALSE) }), error = function(e) { message("  VAROITUS revisioiden pohja: ", conditionMessage(e)); list(sets = list()) })
    x <- Filter(function(z) identical(z$id, id), SEED$sets); if (length(x)) x[[1]] else NULL }
  for (si in seq_along(out$sets)) {
    so <- out$sets[[si]]
    qids <- unlist(lapply(so$charts, function(c) if (identical(c$type, "qtable") && !isTRUE(c$monthly)) vapply(c$rows, function(r) r$id, "")))   # neljännestaulukon tasosarjat: pohjaksi 12 neljännestä
    if (!length(so$growth) && !length(qids)) next
    ps <- Filter(function(x) identical(x$id, so$id), prev$sets); if (!length(ps)) next; ps <- ps[[1]]
    ids <- c(if (length(so$growth)) as.vector(outer(vapply(so$growth, function(r) r$id, ""), c("_qq", "_yy", "_cqq", "_cyy", "_pqq", "_pyy"), paste0)), qids)   # volyymi, arvo ja hinta
    # erittelysivujen tasosarjat (d_): pohjaksi pidempi jakso, jotta muutokset voidaan laskea pohjasta (v/v tarvitsee vuoden taaksepain)
    for (kind in c("series", "mseries")) {
      pl <- ps[[kind]]; if (!length(pl) || !length(so[[kind]])) next
      pper <- unlist(if (kind == "series") ps$periods else ps$mperiods); nk <- if (kind == "series") 8 else 12
      pser <- setNames(pl, vapply(pl, function(x) x$id, ""))
      for (k in seq_along(so[[kind]])) {
        s <- so[[kind]][[k]]; dl <- startsWith(s$id, "d_"); if (!(s$id %in% ids || dl) || is.null(pser[[s$id]])) next
        p <- pser[[s$id]]; rv <- NULL
        if (!identical(p$last, s$last)) {                             # uusi jakso: edellisen ajon arvot pohjaksi
          pv <- vapply(p$values, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
          j <- tail(which(!is.na(pv)), if (dl) nk + (if (kind == "series") 4 else 12) else if (s$id %in% qids) 12 else 8)
          if (length(j)) { rv <- list(date = format(Sys.Date()), last = p$last, vals = as.list(setNames(round(pv[j], 3), pper[j]))); nrev <- nrev + 1 }
        } else if (!is.null(p$rev)) rv <- p$rev                       # ei uutta jaksoa: pohja eteenpain
        else if (s$id %in% qids && !is.null(z <- seed_set(so$id))) {   # neljännestaulukko ilman pohjaa: arkiston tila ennen edellistä julkaisua
          zs <- Filter(function(x) identical(x$id, s$id), z[[kind]])
          if (length(zs) && !identical(zs[[1]]$last, s$last)) {
            zv <- vapply(zs[[1]]$values, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0); zp <- unlist(if (kind == "series") z$periods else z$mperiods)
            j <- tail(which(!is.na(zv)), 12); if (length(j)) { rv <- list(date = "2026-12-17", last = zs[[1]]$last, vals = as.list(setNames(round(zv[j], 3), zp[j]))); nrev <- nrev + 1 } } }
        if (!is.null(rv)) out$sets[[si]][[kind]][[k]]$rev <- rv
      }
    }
  }
  if (nrev) message("Revisiot: uusi pohja ", nrev, " sarjalle")
}
# Kokonaisindikaattorin ensimmaiset arviot (reaaliaikainen tarkentuminen): kunkin kuukauden ensimmainen julkaistu taso ja muutos
# talteen, ja tieto kulkee ajosta toiseen edellisen julkaisun mukana. Seuranta alkoi arkiston ensimmaisesta paivasta (15.11.2026):
# sita ennen julkaistuille kuukausille pohjana on tuon paivan tila (b = 1), ei todellinen ensimmainen arvio.
FIRST_INIT <- "https://raw.githubusercontent.com/spesola/suhdannetilanne/arkisto/2026/2026-11-15.json.gz"
for (si in seq_along(out$sets)) {
  so <- out$sets[[si]]; if (!identical(so$freq, "M") || is.null(so$composite)) next
  pc <- NULL; if (!is.null(prev)) { ps <- Filter(function(x) identical(x$id, so$id), prev$sets); if (length(ps)) pc <- ps[[1]]$composite }
  fs <- if (!is.null(pc$first)) pc$first else {
    a <- tryCatch(local({ con <- gzcon(url(FIRST_INIT)); on.exit(close(con)); fromJSON(paste(readLines(con, encoding = "UTF-8", warn = FALSE), collapse = ""), simplifyVector = FALSE) }),
                  error = function(e) { message("  VAROITUS ensimmaiset arviot: arkiston pohjaa ei saatu (", conditionMessage(e), ")"); NULL })
    as0 <- if (is.null(a)) NULL else Filter(function(x) identical(x$id, so$id), a$sets)
    if (!length(as0)) list(since = today, p = list()) else {
      c0 <- as0[[1]]$composite; pp <- unlist(as0[[1]]$periods); o <- list()
      for (i in seq_along(pp)) if (!is.null(c0$level[[i]]) && !is.null(c0$change[[i]])) o[[pp[i]]] <- list(l = c0$level[[i]], c = c0$change[[i]], d = "2026-11-15", b = 1)
      list(since = "2026-11-15", p = o) } }
  pp <- unlist(so$periods); lv <- so$composite$level; ch <- so$composite$change; nf <- 0
  keep <- tail(pp, 36)
  for (i in which(pp %in% keep)) if (!is.na(lv[i]) && !is.na(ch[i]) && is.null(fs$p[[pp[i]]])) { fs$p[[pp[i]]] <- list(l = lv[i], c = ch[i], d = today); nf <- nf + 1 }
  fs$p <- fs$p[names(fs$p) %in% keep]
  out$sets[[si]]$composite$first <- fs
  if (nf) message("Ensimmaiset arviot: ", nf, " uutta kuukautta (", so$id, ")")
}
if (length(ECB_LOG)) { dir.create(CACHE_DIR, showWarnings = FALSE); writeLines(unique(ECB_LOG), ECB_URLS) }   # seuraavan ajon esihaku
writeLines(toJSON(out, auto_unbox = TRUE, na = "null", null = "null", digits = NA), OUT_PATH)
message("Kirjoitettu ", OUT_PATH)
if (!is.null(YL_OUT) && !is.null(YL_DAYS)) { YL_PATH <- file.path(dirname(OUT_PATH), "yllatys.json")   # yllatysindeksi: paiva- ja kuukausisarja, taulukko ja sarjojen tiedot
  writeLines(toJSON(c(list(days = YL_DAYS), YL_OUT[setdiff(names(YL_OUT), "groups")]), auto_unbox = TRUE, na = "null", null = "null", digits = NA), YL_PATH); message("Kirjoitettu ", YL_PATH) }

# Paikallinen esikatselu: data upotettuna sivupohjaan, avautuu tuplaklikkaamalla
TEMPLATE <- "clock_template.html"
if (file.exists(TEMPLATE)) {
  json <- gsub("</", "<\\/", paste(readLines(OUT_PATH, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE)
  tpl  <- paste(readLines(TEMPLATE, encoding = "UTF-8"), collapse = "\n")
  writeLines(sub("__DATA__", json, tpl, fixed = TRUE), "suhdannetilanne.html", useBytes = TRUE)
  message("Kirjoitettu suhdannetilanne.html (avaa selaimessa)")
}
message(sprintf("StatFin: %d kyselyä, %d muuttumatonta hakua levyltä", PX_N[["haku"]], PX_N[["levy"]]))
if (length(CHECKS) && identical(Sys.getenv("STRICT"), "1")) {
  message("STRICT: lopetetaan virhekoodilla tarkistushuomioiden vuoksi"); quit(status = 1)
}
