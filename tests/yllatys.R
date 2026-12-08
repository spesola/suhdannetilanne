# Yllatysindeksin testit: Rscript tests/yllatys.R [lahtodata.csv(.gz)] [laskentapaiva]
# Oletuksena kiinteä aineisto tests/yllatys_data.csv.gz (haettu 8.12.2026); putken tuorein aineisto: cache/yllatys_data.csv.
suppressPackageStartupMessages(library(jsonlite))
source("yllatys.R")
args <- commandArgs(trailingOnly = TRUE)
f <- if (length(args) >= 1) args[1] else "tests/yllatys_data.csv.gz"
tanaan <- as.Date(if (length(args) >= 2) args[2] else if (length(args) >= 1) Sys.Date() else "2026-12-08")

cfg <- fromJSON("series.json", simplifyVector = FALSE)$yllatys
par <- modifyList(YL_PAR, cfg[intersect(names(cfg), names(YL_PAR))])
D <- read.csv(f, colClasses = c("character", "character", "numeric"))
sarjat <- lapply(cfg$series, function(y) { d <- D[D$id == y$id, ]
  list(id = y$id, ryhma = y$group, tr = y$tr, viive = y$lag, kaannetty = isTRUE(y$invert), kk = d$kk, x = d$x) })

virheet <- 0
ok <- function(ehto, viesti) { cat(if (ehto) "  ok    " else "  VIRHE ", viesti, "\n", sep = ""); if (!ehto) virheet <<- virheet + 1 }

R <- yllatys_laske(sarjat, tanaan, par)

cat("1. Ei tulevaisuusvuotoa (data lyhennetään kuukauteen k)\n")
set.seed(1)
for (s in sarjat) {
  d <- yllatykset(s$kk, yl_muunnos(s$x, s$tr), s$kaannetty, par$min_obs, par$pmax)
  ks <- unique(c(sample(d$kk, min(5, nrow(d))), d$kk[nrow(d)]))
  dif <- vapply(ks, function(k) { n <- match(k, s$kk)
    d2 <- yllatykset(s$kk[1:n], yl_muunnos(s$x[1:n], s$tr), s$kaannetty, par$min_obs, par$pmax)
    a <- d[d$kk == k, ]; b <- d2[d2$kk == k, ]
    if (nrow(b) != 1) return(Inf)
    max(abs(a$odotus - b$odotus), abs(a$e - b$e)) }, 0)
  ok(max(dif) < 1e-10, sprintf("%-11s %d kuukautta, suurin ero %.1e", s$id, length(ks), max(dif)))
}

cat("2. Skaalaus ja ryhmien summa\n")
ok(abs(popsd(R$I$kokonais) - 100) < 1e-8, sprintf("päiväindeksin populaatiokeskihajonta %.10f", popsd(R$I$kokonais)))
ok(max(abs(rowSums(R$I$ryhmat) - R$I$kokonais)) < 1e-8, "ryhmät summautuvat kokonaisindeksiin (päivät)")
ok(max(abs(rowSums(R$kk$ryhmat) - R$kk$kokonais)) < 1e-8, "ryhmät summautuvat kokonaisindeksiin (kuukaudet)")
ok(R$I$pv[1] == as.Date(par$alku) && tail(R$I$pv, 1) == tanaan, "päiväsarja alusta laskentapäivään")
ok(all(R$kk$pv == c(kk_loppu(head(R$kk$kk, -1)), tanaan)), "kuukausisarja: kuukauden viimeinen päivä, kuluva kuukausi laskentapäivänä")

cat("3. Painot ja yllätykset\n")
ok(abs(sum(R$w) - 1) < 1e-12, sprintf("painojen summa %.12f", sum(R$w)))
ok(all(R$diag$id %in% R$Y$id), "jokaisessa sarjassa on yllätyksiä")
ok(all(abs(R$Y$yllatys) <= 3), sprintf("yllätykset välillä [-3, 3] (min %.2f, max %.2f)", min(R$Y$yllatys), max(R$Y$yllatys)))
ok(all(R$Y$julk <= tanaan), "julkaisupäivä enintään laskentapäivä")
v <- R$taulu$vaikutus; ika <- as.numeric(tanaan - R$taulu$julk)
ok(max(abs(v - ifelse(ika < par$cut, R$I$kerroin * R$taulu$w * R$taulu$yllatys * 0.5^(ika / par$hl), 0))) < 1e-12, "vaikutus nyt = kerroin * w * yllätys * puoliintuminen")

cat("4. Synteettinen AR(1), phi = 0.6, n = 300 (20 toistoa)\n")
kk300 <- sprintf("%04d-%02d", 2000 + (0:299) %/% 12, (0:299) %% 12 + 1)
S <- lapply(1:20, function(i) { set.seed(i); yllatykset(kk300, as.numeric(arima.sim(list(ar = 0.6), n = 300))) })
tp <- table(unlist(lapply(S, function(d) d$p))); e <- unlist(lapply(S, function(d) d$e))
ok(names(which.max(tp)) == "1" && tp[["1"]] / sum(tp) > 0.5, sprintf("valittu p useimmiten 1 (%s)", paste(names(tp), tp, sep = ": ", collapse = ", ")))
ok(abs(mean(e)) < 0.05, sprintf("virheiden keskiarvo %.4f (sd %.3f, n = %d)", mean(e), sd(e), length(e)))
set.seed(42); z <- as.numeric(arima.sim(list(ar = 0.6), n = 300))
h <- z[1:100]; b <- lm.fit(cbind(1, h[1:99]), h[2:100])$coefficients            # AR(1)-ennuste kasin
ok(abs(ar_ennuste(h, pmax = 1)[["odotus"]] - (b[1] + b[2] * h[100])) < 1e-12, "ar_ennuste = OLS-ennuste (p = 1)")
ok(is.na(ar_ennuste(h[1:35])[["odotus"]]), "alle min_obs havaintoa: ei odotusta")

cat("5. Sarjat\n")
dg <- R$diag
cat(sprintf("  %-11s %5s %8s %9s %8s\n", "sarja", "n", "1. enn.", "sd(e)", "viim."))
cat(sprintf("  %-11s %5d %8s %9.3f %8.2f\n", dg$id, dg$n, dg$eka, dg$sd, dg$viim), sep = "")
cat(sprintf("\nIndeksi %s: %.1f, kerroin %.3f\n", format(tanaan), tail(R$I$kokonais, 1), R$I$kerroin))
if (virheet) { cat(virheet, "virhettä\n"); quit(status = 1) } else cat("Kaikki testit ok\n")
