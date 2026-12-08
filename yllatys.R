# =====================================================================
# Yllatysindeksi: ovatko kuukausittaisten suhdanneindikaattorien julkaistut luvut olleet odotettua parempia (+)
# vai heikompia (-). Odotus on aikasarjamallin (AR(p), laajeneva ikkuna) yhden askeleen ennuste, ei konsensusennuste.
# Taso skaalataan niin, etta paivaindeksin keskihajonta = 100.
# Kaytetaan pipeline.R:ssa (sarjat series.json: yllatys) ja testeissa (tests/yllatys.R). Vain base R ja stats.
# =====================================================================

YL_PAR <- list(alku = "2013-01-01", hl = 30, cut = 180, min_obs = 36, pmax = 6)

popsd <- function(x) sqrt(mean((x - mean(x))^2))

# muunnos z: lvl = x, dlog = 100 * (ln x_t - ln x_t-1), yoy = 100 * (ln x_t - ln x_t-12); x peräkkäisiltä kuukausilta
yl_muunnos <- function(x, tr) {
  n <- length(x); lagk <- function(k) c(rep(NA_real_, k), x)[seq_len(n)]
  z <- suppressWarnings(switch(tr,
    lvl  = as.numeric(x),
    dlog = 100 * (log(x) - log(lagk(1))),
    yoy  = 100 * (log(x) - log(lagk(12))),
    stop("Tuntematon muunnos: ", tr)))
  z[!is.finite(z)] <- NA_real_
  z
}

# AR(p) vakiolla OLS:lla (lm.fit), p = 1..pmax valitaan AIC:lla; p sallitaan vain, jos n >= p + 24.
# h: aiemmat havainnot aikajarjestyksessa (puuttuvat jatetaan pois). Palauttaa odotuksen ja valitun p:n.
ar_ennuste <- function(h, pmax = YL_PAR$pmax, min_obs = YL_PAR$min_obs) {
  h <- h[!is.na(h)]; n <- length(h)
  if (n < min_obs) return(c(odotus = NA_real_, p = NA_real_))
  best <- NULL
  for (p in seq_len(pmax)) {
    if (n < p + 24) break
    m <- n - p
    X <- cbind(1, vapply(seq_len(p), function(j) h[(p + 1 - j):(n - j)], numeric(m)))
    f <- lm.fit(X, h[(p + 1):n])
    aic <- m * log(sum(f$residuals^2) / m) + 2 * (p + 1)
    if (is.null(best) || aic < best$aic) best <- list(aic = aic, p = p, b = f$coefficients)
  }
  if (is.null(best)) return(c(odotus = NA_real_, p = NA_real_))
  b <- best$b; b[is.na(b)] <- 0
  c(odotus = unname(b[1] + sum(b[-1] * h[n:(n - best$p + 1)])), p = best$p)
}

# Yllatykset kuukausittain: odotus kuukaudelle k vain kuukautta k edeltavista havainnoista, virhe e = z - odotus,
# yllatys = etumerkki * e / popsd(e) rajattuna valille [-3, 3]. kk: "YYYY-MM", z: muunnettu sarja.
yllatykset <- function(kk, z, kaannetty = FALSE, min_obs = YL_PAR$min_obs, pmax = YL_PAR$pmax) {
  ok <- which(!is.na(z))
  f <- vapply(ok, function(k) ar_ennuste(z[seq_len(k - 1)], pmax, min_obs), c(odotus = 0, p = 0))
  d <- data.frame(kk = kk[ok], z = z[ok], odotus = f["odotus", ], p = f["p", ], stringsAsFactors = FALSE)
  d <- d[!is.na(d$odotus), , drop = FALSE]; rownames(d) <- NULL
  d$e <- d$z - d$odotus
  s <- if (nrow(d)) popsd(d$e) else NA_real_
  d$yllatys <- pmin(3, pmax(-3, (if (kaannetty) -1 else 1) * d$e / s))
  attr(d, "sd") <- s
  d
}

kk_loppu <- function(kk) {                     # kuukauden viimeinen paiva
  y <- as.integer(substr(kk, 1, 4)); m <- as.integer(substr(kk, 6, 7))
  as.Date(sprintf("%04d-%02d-01", y + m %/% 12, m %% 12 + 1)) - 1
}
julkaisupaiva <- function(kk, viive, tanaan) pmin(kk_loppu(kk) + viive, as.Date(tanaan))

# Painot: ryhmat tasapainoisesti ja ryhman sisalla sarjat tasapainoisesti, w = 1 / (ryhmia * ryhman sarjoja)
yl_painot <- function(ryhma) { n_g <- table(ryhma); as.numeric(1 / (length(n_g) * n_g[ryhma])) }

# Paivaindeksi: Y = data.frame(ryhma, w, yllatys, julk). I_g(t) = sum w * yllatys * 0.5^((t - julk) / hl), kun 0 <= t - julk < cut.
# Kokonaisindeksi = ryhmien summa; kokonaisindeksi ja ryhmat kerrotaan samalla kertoimella 100 / popsd(kokonaisindeksi).
yllatysindeksi <- function(Y, alku = YL_PAR$alku, tanaan = Sys.Date(), hl = YL_PAR$hl, cut = YL_PAR$cut) {
  pv <- seq(as.Date(alku), as.Date(tanaan), by = "day"); N <- length(pv)
  ryhmat <- unique(Y$ryhma)
  G <- matrix(0, N, length(ryhmat), dimnames = list(NULL, ryhmat))
  ika <- 0:(cut - 1); ker <- 0.5^(ika / hl)
  for (i in seq_len(nrow(Y))) {
    j <- as.integer(Y$julk[i] - pv[1]) + 1 + ika          # paivat julk .. julk + cut - 1
    k <- j >= 1 & j <= N
    if (any(k)) G[j[k], Y$ryhma[i]] <- G[j[k], Y$ryhma[i]] + Y$w[i] * Y$yllatys[i] * ker[k]
  }
  tot <- rowSums(G); kerroin <- 100 / popsd(tot)
  list(pv = pv, kokonais = tot * kerroin, ryhmat = G * kerroin, kerroin = kerroin)
}

# Kuukausisarja paivaindeksista: kuukauden viimeinen paiva, kuluvalta kuukaudelta laskentapaiva
yl_kuukaudet <- function(I) {
  kk <- unique(format(I$pv, "%Y-%m"))
  i <- vapply(kk, function(m) max(which(format(I$pv, "%Y-%m") == m)), 0L)
  list(kk = kk, pv = I$pv[i], kokonais = I$kokonais[i], ryhmat = I$ryhmat[i, , drop = FALSE])
}

# Koko laskenta. sarjat: list(id, ryhma, tr, viive, kaannetty, kk, x), x julkaistu luku peräkkäisiltä kuukausilta (puuttuva = NA)
yllatys_laske <- function(sarjat, tanaan = Sys.Date(), par = YL_PAR) {
  tanaan <- as.Date(tanaan)
  ryhma <- vapply(sarjat, function(s) s$ryhma, ""); w <- yl_painot(ryhma)
  Ys <- lapply(seq_along(sarjat), function(i) { s <- sarjat[[i]]
    d <- yllatykset(s$kk, yl_muunnos(s$x, s$tr), isTRUE(s$kaannetty), par$min_obs, par$pmax)
    d$x <- s$x[match(d$kk, s$kk)]
    d$id <- rep(s$id, nrow(d)); d$ryhma <- rep(s$ryhma, nrow(d)); d$w <- rep(w[i], nrow(d))
    d$julk <- julkaisupaiva(d$kk, s$viive, tanaan)
    d })
  sds <- vapply(Ys, function(d) attr(d, "sd"), 0)
  Y <- do.call(rbind, Ys)
  I <- yllatysindeksi(Y, par$alku, tanaan, par$hl, par$cut)
  taulu <- do.call(rbind, lapply(seq_along(sarjat), function(i) { d <- Ys[[i]]; if (!nrow(d)) return(NULL); r <- d[nrow(d), ]
    ika <- as.numeric(tanaan - r$julk)
    data.frame(id = r$id, ryhma = r$ryhma, tr = sarjat[[i]]$tr, kk = r$kk, julk = r$julk, x = r$x, arvo = r$z, odotus = r$odotus,
               yllatys = r$yllatys, w = r$w, vaikutus = if (ika < par$cut) I$kerroin * r$w * r$yllatys * 0.5^(ika / par$hl) else 0,
               stringsAsFactors = FALSE) }))
  diag <- data.frame(id = vapply(sarjat, function(s) s$id, ""), n = vapply(sarjat, function(s) sum(!is.na(yl_muunnos(s$x, s$tr))), 0L),
                     eka = vapply(Ys, function(d) if (nrow(d)) d$kk[1] else NA_character_, ""), sd = sds,
                     viim = vapply(Ys, function(d) if (nrow(d)) d$yllatys[nrow(d)] else NA_real_, 0), stringsAsFactors = FALSE)
  list(Y = Y, I = I, kk = yl_kuukaudet(I), taulu = taulu, diag = diag, w = setNames(w, vapply(sarjat, function(s) s$id, "")))
}
