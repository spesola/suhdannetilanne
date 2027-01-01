# Ohjeet Claudelle: suhdannetilanne.fi

Yksityinen, ei-kaupallinen sivu Suomen talouden suhdannetilanteesta avoimista tilastoista. Repo on julkinen: älä kirjoita tänne, commit-viesteihin tai sivulle henkilötietoja, sähköpostiosoitteita tai viittauksia ylläpitäjän työnantajaan.

## Rakenne
- `series.json`: sarjat (lähde, muunnokset), välilehdet (`sets`), kuviot (`charts`), taulukot ja tekstit.
- `pipeline.R`: hakee datan, laskee ja kirjoittaa `clock.json`. Tarkistukset kerätään `CHECKS`-listaan (`meta.checks`).
- `clock_template.html`: koko sivu (CSS + JS) yhdessä tiedostossa. Data upotetaan paikkaan `__DATA__`, git-loki paikkaan `/*__COMMITS__*/[]`.
- `tools/kokoa_sivu.py pohja data ulos`: kokoaa sivun yhdeksi tiedostoksi. `--julkaise public` kokoaa julkaisun: skripti ja data tiedostoihin `v/<nimi>.<tiiviste>`, välilehdille omat sivut ja sivustokartta. `tools/tarkistus_issue.py`: tarkistushuomiot GitHub-issueksi.
- `src/worker.js` + `wrangler.jsonc`: Cloudflare Worker (staattinen sivu ja ajastus, joka käynnistää GitHub-ajon).
- `.github/workflows/update.yml`: täysajo tai pikajulkaisu. `valvonta.yml`: issue, jos julkaistu data on yli 26 h vanha.

- Osoitteet: julkaistulla sivulla `/nakyma#valinta~kuvio` (esim. `/julkinen-talous#velka`), yhden tiedoston versiossa ja koodin sisällä `#nakyma/valinta~kuvio`. Lue ja muuta osoitetta vain funktioilla `osNyt`, `osUrl`, `osVie` ja `osVaihda`. Välilehtien otsikot ja kuvaukset: pohjan `sivut`-lohko.

## Komennot
- Muutokset pushataan suoraan mainiin (ei erillisiä haaroja eikä PR:iä). Push ei julkaise sivua: julkaisu pikajulkaisulla tai täysajolla (alla). Pelkät `?luonnos`-muutokset julkaistaan pikajulkaisulla heti pushin jälkeen kysymättä.
- Paikallinen sivu julkaistulla datalla:
  `curl -s https://suhdannetilanne.fi/clock.json -o /tmp/r/clock.json && python3 tools/kokoa_sivu.py clock_template.html /tmp/r/clock.json /tmp/r/index.html`, sitten `python3 -m http.server` hakemistossa `/tmp/r`.
- Testit: `node tests/smoke.js <html>` (estää julkaisun, jos sivu on rikki) (osoitteet ja välilehtien vaihto testataan vain julkaisuversiosta: `kokoa_sivu.py --julkaise <kansio>` ja `smoke.js <kansio>/index.html`) ja `node tests/visual.js` (kiinteä aineisto `tests/visual/fixture.json.gz`). Tarkoituksellisen muutoksen jälkeen `node tests/visual.js --update`.
- Yllätysindeksi (kokeellinen, `yllatys.R`, asetukset `series.json`: `yllatys`): `Rscript tests/yllatys.R` (kiinteä aineisto) tai `Rscript tests/yllatys.R cache/yllatys_data.csv`. Päiväsarja `yllatys.json` julkaistaan sivuston juureen.
- Pikajulkaisu (vain sivupohja, data edellisestä julkaisusta, noin 2 min):
  `gh api -X POST repos/spesola/suhdannetilanne/actions/workflows/update.yml/dispatches -f ref=main -f 'inputs[pika]=true'`
- Täysajo (tarvitaan, kun `series.json` tai `pipeline.R` muuttuu, myös pelkät kuvioasetukset; 10–30 min): sama ilman `inputs[pika]`.
- Ajon odotus: `until [ "$(gh run list -w update.yml -L 1 --json status -q '.[0].status')" = completed ]; do sleep 15; done`
- Yhden sarjan tai välilehden testaus R:llä: ota `pipeline.R`:n alku riviin `for (set in cfg$sets) {` asti, suodata `cfg$sets` ja aja `LANG=C.UTF-8 Rscript`.

## Kieli ja tyyli
- Sivun tekstit ja commit-viestit suomeksi, neutraali asiatyyli (VM-rekisteri): ei ajatusviivoja, ei emojeja, ei puhekieltä. Ääkköset aina oikein.
- Sivun Muutokset-osioon tulevat vain sisältöä koskevat ja isot, olennaiset ulkoasumuutokset. Merkitse ne commit-viestiin trailerilla `Muutosloki: <käyttäjälle näkyvä teksti>` (tai `Muutosloki: kyllä`, jolloin näytetään otsikkorivi). Vanhat valinnat ja tekstien korjaukset: `muutosloki.tsv`. Muut commitit eivät näy sivulla.
- Ennen isompia ulkoasumuutoksia luonnos: kuvakaappaukset vaihtoehdoista tai kokeilu `?luonnos`-parametrin taakse (`html.luonnos`-luokka). Nykyinen ulkoasu (etusivu maisemineen, pienoiskartta ja indikaattoritaulukko, 14.12.2026) käyttää tyylien etuliitteinä luokkia `html.uusi`, `html.tausta` ja `html.maisema` (aina päällä). Valmis luonnos viedään käyttöön siirtämällä sen säännöt `html.luonnos`-luokasta `html.uusi`-luokkaan.

## Ulkoasun periaatteet
- Korteton ulkoasu: osiot erotetaan viivoilla, ei laatikoilla. Pastelliväripaletti `:root`-muuttujissa (`--q-up/turn/down/rec`, `--g1..--g8`).
- Y-akseli nollasta, kun vaihtelu on vähintään 60 % tasosta (`zeroAx`), ja palkit aina nollasta, muuten katkaistu akseli merkitään vinoviivoilla. Kuvion `zero: true/false` ohittaa säännön.
- Sama erä samalla värillä kaikissa kuvioissa (`stackColors`). Huom: kuvion `colors` on sivulla yhteinen sarjatunnukselle; jos sama sarja tarvitsee eri värin eri kuviossa, tee sarjasta kopio omalla tunnuksella.
- Kiinteät värit vertailukuvioissa: Suomi `--fg`, euroalue `--g2`, Saksa `--g3`, Yhdysvallat `--g6`, Ruotsi `--accent`; kotitaloudet `--accent`, yritykset `--g2`; valtionhallinto `--g1`, kunnat `--g2`, hyvinvointialueet `--g3`, sosiaaliturvarahastot `--g6`. YKHI on KHI:n rinnalla musta katkoviiva.
- Kuvioasetuksia: `size: "half"` (puolikas), `wide: true` (täysleveä), `tt` (leveä + erittelypalsta), oletus kolmannes. `from`: vuosi tai `"YYYY-MM"`. `hideLines`: viiva vain erittelyssä.
- Pariton määrä puolikkaita kortteja: viimeinen täysleveäksi.
- Julkisen talouden alasektorien sivuilla sama järjestys: rahoitusasema ja velka vierekkäin, vuosimuutokset, rakenteet, sitten sektorin omat kuviot. Kuntien ja hyvinvointialueiden velka tulee rahoitustilinpidosta (`rtp/11n9`), koska EDP-velkaa ei julkaista niistä erikseen.

## Data ja sisältö
- Sektorirajat: sosiaali- ja terveyspalvelut siirtyivät kunnilta hyvinvointialueille vuoden 2023 alussa. Kuntien ja hyvinvointialueiden rakennekuviot alkavat 12/2023 (liukuva summa), vuosimuutokset 12/2024. Kela ja työttömyysvakuutus kuuluvat sosiaaliturvarahastoihin (S13149).
- Kokonaisindikaattorin ennakko: raja 10/18 sarjaa (`COMP_MIN` 0,55), puuttuva sarja jatkaa viimeistä muutostaan vaimennettuna (`PRE_D`). Sivu lukee rajan ja vaimennuksen datasta (`composite.min`, `pre_d`). Sama laskenta on sivulla funktiossa `lvlCF`: muuta molemmat. EU-vertailun raja on erikseen 0,75.
- Alasektorien tulot ja menot ovat sulauttamattomia (OTRU/OTEU): sisältävät siirrot muiden julkisyhteisöjen kanssa.
- Kuntien ja hyvinvointialueiden kirjanpito: Valtiokonttorin neljännesvuosiraportointi (KKNR, HHKNR), kaikkien raportoijien summa vuodesta 2023. Raportoijakohtainen pohja `data/kuntatalous_raportit.csv`, uudet ja jälkikorjatut raportit haetaan välimuistiin (`fetch_kt`). Helsingin sote on HHKNR:ssä, ei KKNR:ssä.
- BKT-ennusteet (`series.json`: `forecast`): kun VM:n, Suomen Pankin, Etlan, Laboren, PTT:n, komission, OECD:n tai IMF:n rivi `rows` päivittyy, siirrä vanha rivi listan `history.rows` loppuun (`[julkaisupäivä, luku, luku]`). Uusin ennuste luetaan aina riviltä `rows`.
- Älä keksi dataa. Tarkista luvut lähteestä (StatFin PxWeb, Eurostat). Julkaisemattomia ennusteita ei lisätä.
- StatFin: vältä turhia kyselyjä (rajoitus); putki käyttää levyvälimuistia.

## Valvonta ja ajastus
- Worker ajastaa arkisin (`mon-fri`; Cloudflaren cronissa 1 = sunnuntai, älä käytä `1-5`). GitHubin oma ajastus on varmistus ja viivästyy usein tunteja.
- Täysajon tarkistushuomiot menevät issueen (label `tarkistus`), puuttuva ajo issueen (label `valvonta`). Issue sulkeutuu itsestään, kun kaikki on kunnossa.
- FRED haetaan virallisesta rajapinnasta, jos GitHubin salaisuus `FRED_API_KEY` on asetettu, muuten CSV-osoitteesta, joka vastaa ajokoneille ajoittain 403.
- Salaisuudet (GH_TOKEN, FRED_API_KEY, Cloudflare-avaimet) vain Cloudflaren ja GitHubin asetuksiin, ei repoon eikä keskusteluun.
