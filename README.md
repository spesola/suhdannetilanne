# Suhdannetilanne

Suomen suhdannetilanne kuukausi- ja neljännesvuosi-indikaattoreista. Henkilökohtainen kokeilu.

- `series.json`: sarjat, ryhmät ja tekstit
- `pipeline.R`: hakee datan (Tilastokeskus, Eurostat, EKP, Suomen Pankki, FRED), laskee trendipoikkeamat ja kirjoittaa `clock.json` ja `suhdannetilanne.html`
- `clock_template.html`: sivupohja, johon data upotetaan

Paikallisesti: `LANG=C.UTF-8 Rscript pipeline.R`, avaa `suhdannetilanne.html`.

Julkaisu: GitHub Actions ajaa putken arkisin ja julkaisee `public/`-kansion Cloudflare Workersiin (`wrangler.jsonc`). `STRICT=1` merkitsee ajon epäonnistuneeksi, jos sarja on vanhentunut tai tuli välimuistista; sivu julkaistaan silti.

## Yllätysindeksi (kokeellinen)

Kertoo, ovatko kuukausittaisten suhdanneindikaattorien julkaistut luvut olleet odotettua parempia (+) vai heikompia (−). Odotus on kunkin sarjan AR(p)-mallin yhden askeleen ennuste (laajeneva ikkuna, p = 1–6 AIC:lla), ei konsensusennuste. Yllätys on ennustevirhe jaettuna sarjan virheiden keskihajonnalla, rajattuna välille ±3. Yllätyksen vaikutus puoliintuu 30 päivässä ja päättyy 180 päivän jälkeen; ryhmät ja ryhmän sarjat painotetaan tasan. Taso skaalataan niin, että päiväindeksin keskihajonta vuodesta 2013 on 100.

- `yllatys.R`: funktiot `ar_ennuste()`, `yllatykset()` ja `yllatysindeksi()` sekä koko laskenta (`yllatys_laske()`)
- `series.json`, avain `yllatys`: sarjat, ryhmät, muunnokset, julkaisuviiveet ja parametrit
- Sivulla Kokeelliset-ryhmän indikaattori (`series.json`: `yllatysindeksi`, lähde `yllatys`): kuukauden viimeisen päivän arvo, ryhmien osuudet osatekijäkuviona. Kartan taso on indeksi suhteessa omaan historiaansa, ei trendiin.
- `yllatys.json`: päivä- ja kuukausisarja, ryhmien osuudet, kunkin sarjan viimeisin julkaisu (kuukausi, julkaisupäivä, arvo, odotus, yllätys, vaikutus nyt) ja sarjojen tiedot; julkaistu osoitteessa https://suhdannetilanne.fi/yllatys.json
- Testit: `Rscript tests/yllatys.R` (kiinteä aineisto `tests/yllatys_data.csv.gz`) tai `Rscript tests/yllatys.R cache/yllatys_data.csv` (putken tuorein lähtödata)

Rajoitukset:

- Pseudoreaaliaikainen: käytetään uusinta dataa, ei alkuperäisiä julkaisuvintageja. Ensimmäiset julkaistut luvut poikkeavat usein nykyisistä, joten historiallinen indeksi ei ole sama kuin julkaisuhetkellä laskettu. (Julkaistun sivun päivittäinen tila arkistoidaan `arkisto`-haaraan marraskuusta 2026 alkaen.)
- Keskihajonnat ja skaalaus lasketaan koko aineistosta, joten historia muuttuu vähän jokaisen päivityksen yhteydessä.
- Julkaisupäivät ovat likiarvoja kiinteistä viiveistä (viitekuukauden loppu + sarjan viive, enintään laskentapäivä). Jos arvioitu päivä on tulevaisuudessa, käytetään laskentapäivää, joten uusimman julkaisun vaikutus ei ala hiipua ennen arvioitua päivää.
- Odotus on yksinkertainen tilastollinen malli, ei markkinoiden tai ekonomistien odotus.

Data: lähteiden omat lisenssit, esim. Tilastokeskus CC BY 4.0.
