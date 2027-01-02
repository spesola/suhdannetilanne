// Savutesti ennen julkaisua: avaa kaikki nakymat kahdella leveydella ja klikkaa Reaalitalouden rivit.
// Epaonnistuu, jos konsoliin tulee virhe, sivu vierii sivusuunnassa tai keskeinen sisalto puuttuu.
const { chromium } = require("playwright");
const path = require("path"), fs = require("fs"), http = require("http");
// sivu tarjoillaan paikallisella palvelimella kuten julkaisussa (fontit ja muut tiedostot samasta osoitteesta)
const full = path.resolve(process.argv[2] || "public/index.html"), root = path.dirname(full);
const TYPES = { ".html": "text/html; charset=utf-8", ".js": "text/javascript; charset=utf-8", ".json": "application/json", ".svg": "image/svg+xml", ".woff2": "font/woff2", ".xml": "application/xml" };
const srv = http.createServer((q, r) => { const u = decodeURIComponent(q.url.split("?")[0]), f0 = path.join(root, u === "/" ? path.basename(full) : u), f = path.extname(f0) ? f0 : f0 + ".html";   // /reaalitalous -> reaalitalous.html kuten Cloudflaressa
  if (!f.startsWith(root) || !fs.existsSync(f) || fs.statSync(f).isDirectory()) { r.writeHead(404); r.end(); return; }
  r.writeHead(200, { "Content-Type": TYPES[path.extname(f)] || "application/octet-stream" }); fs.createReadStream(f).pipe(r); });
let file;
(async () => {
  await new Promise(ok => srv.listen(0, "127.0.0.1", ok)); file = `http://127.0.0.1:${srv.address().port}/`;
  const b = await chromium.launch(process.env.PW_CHANNEL ? { channel: process.env.PW_CHANNEL } : {}); const fails = [];   // CI: järjestelmän Chrome, jos saatavilla (ei apt-asennuksia)
  // rivin klikkaus ilman Playwrightin vakausodotusta (rivi liukuu paikalleen, odotus vei ~0,9 s klikkausta kohden); peittävä elementti tarkistetaan itse
  const settle = p => p.waitForFunction(() => document.getAnimations().every(a => a.playState !== "running" || a.effect?.getComputedTiming().iterations === Infinity), null, { timeout: 3000 }).catch(() => {});   // näkymän vaihto (liuku) valmis
  const tap = async (p, sel, fails, lbl) => { await p.waitForSelector(sel, { state: "visible", timeout: 3000 }).catch(() => {});   // paluu erittelysivulta voi viedä hetken
    const ok = await p.$eval(sel, e => { e.scrollIntoView({ block: "center" }); const r = e.getBoundingClientRect(), t = document.elementFromPoint(r.x + Math.min(20, r.width / 2), r.y + r.height / 2); return !!t && (t === e || e.contains(t)); });
    if (!ok) fails.push(`${lbl}: ${sel} on toisen elementin peittämä`); await p.click(sel, { force: true }); };
  await Promise.all([1440, 360].map(async w => {                       // leveydet rinnakkain, kumpikin omassa ikkunassaan
    const p = await b.newPage({ viewport: { width: w, height: 900 } });   // oma konteksti: erillinen localStorage
    p.on("pageerror", e => fails.push(`${w}px: JS-virhe: ${e.message}`));
    p.on("console", m => { if (m.type() === "error" && !/fonts\.g/.test(m.text())) fails.push(`${w}px: konsoli: ${m.text()}`); });
    for (const h of ["#suhdanne", "#reaalitalous", "#rahoitus", "#rahoitus/luotonanto", "#julkinen-talous", "#julkinen-talous/velka", "#julkinen-talous/valtionhallinto"]) {
      await p.goto(file + h); await p.waitForTimeout(800);
      const r = await p.evaluate(() => ({ sw: document.documentElement.scrollWidth, iw: innerWidth,
        pts: document.querySelectorAll("#clock g.pt").length, rows: document.querySelectorAll("#grTable tr.pick").length,
        charts: document.querySelectorAll("#charts .fcard, #grCharts .fcard").length, osiot: document.querySelectorAll("#charts.osiot > .secnav button").length }));
      if (r.sw > r.iw + 1) fails.push(`${w}px ${h}: vaakavieritys ${r.sw} > ${r.iw}`);
      const pii = await p.evaluate(() => [...document.querySelectorAll("dialog[id]")].filter(d => { if (d.open) return false; d.showModal(); const b = d.getBoundingClientRect(); d.close(); return b.width < 100 || b.height < 20; }).map(d => d.id));   // näkymätön avattu ikkuna jumittaisi sivun
      if (pii.length) fails.push(`${w}px ${h}: ikkuna avautuu näkymättömänä (${pii.join(", ")})`);
      if (h === "#suhdanne") {                                         // etusivu: aalto, aurinko, taivas, pienoiskartta, ja indikaattoritaulukko
        const wv = await p.evaluate(() => ({ sun: !!document.querySelector("svg.wv .wvsun"),
          sky: (() => { const k = document.querySelector(".hero > .wvsky"); return !!k && k.getBoundingClientRect().height > 50; })(),
          sq: document.querySelectorAll("#summary .sqv .wvsq i").length, grp: document.querySelectorAll("#hm tr.hgv").length }));
        if (!wv.sun || !wv.sky || wv.sq < 5 || wv.grp < 3) fails.push(`${w}px ${h}: etusivu puutteellinen ${JSON.stringify(wv)}`);
        if (w <= 860) {                                                // kapealla julkaisulista on kuvion alla: ei saa häipyä vieritettäessä
          const ub = await p.evaluate(async () => { const u = document.querySelector(".hero .ubox"); if (!u) return "puuttuu"; u.scrollIntoView({ block: "center" }); await new Promise(ok => setTimeout(ok, 300)); const c = getComputedStyle(u); return c.visibility === "visible" && +c.opacity > .99 ? "" : `opacity ${c.opacity}, ${c.visibility}`; });
          if (ub) fails.push(`${w}px ${h}: julkaisulista ei näy (${ub})`); await p.evaluate(() => scrollTo(0, 0)); }
        // rivi avaa kuvion ikkunaan, nuoli vaihtaa rivin ja Esc sulkee; kokonaisindikaattorin rivillä ryhmien osuudet
        await p.evaluate(() => document.querySelector("#hm tr[data-id=rak_luv] th").click());
        await p.waitForSelector("#rivi[open] #rivB svg", { timeout: 8000 }).catch(() => fails.push(`${w}px ${h}: taulukon rivi ei avaa kuviota`));
        const o1 = await p.evaluate(() => document.querySelector("#rivB h3")?.textContent); await p.keyboard.press("ArrowRight");
        await p.waitForFunction(o1 => { const x = document.querySelector("#rivB h3"); return !!x && x.textContent !== o1; }, o1, { timeout: 4000 }).catch(() => fails.push(`${w}px ${h}: nuoli ei vaihda ikkunan kuviota`));
        await p.keyboard.press("Escape"); await p.waitForFunction(() => !document.querySelector("#rivi").open, null, { timeout: 4000 }).catch(() => fails.push(`${w}px ${h}: kuvioikkuna ei sulkeudu`));
        await p.evaluate(() => document.querySelector("#hm tr.tot th").click());
        await p.waitForFunction(() => /ryhmien osuudet/.test((document.querySelector("#rivi[open] #rivB h3") || {}).textContent), null, { timeout: 4000 }).catch(() => fails.push(`${w}px ${h}: kokonaisindikaattorin kuvio ei avaudu`));
        await p.keyboard.press("Escape"); await p.waitForFunction(() => !document.querySelector("#rivi").open, null, { timeout: 4000 }).catch(() => fails.push(`${w}px ${h}: kuvioikkuna ei sulkeudu`));
      }
      if (h !== "#suhdanne" && await p.evaluate(() => { const k = document.querySelector(".hero > .wvsky"); return !!k && getComputedStyle(k).display !== "none" && k.getBoundingClientRect().height > 50; })) fails.push(`${w}px ${h}: etusivun taivas näkyy väärällä välilehdellä`);
      if (h === "#reaalitalous" && r.rows < 5) fails.push(`${w}px ${h}: taulukossa vain ${r.rows} rivia`);
      if (h === "#rahoitus" && (r.charts < 1 || r.osiot < 3)) fails.push(`${w}px ${h}: ensimmäinen osio puutteellinen (${r.charts} kuviota, ${r.osiot} osiopainiketta)`);   // osiot välilehtinä (20.12.2026)
      if (h === "#rahoitus/luotonanto" && r.charts < 3) fails.push(`${w}px ${h}: osiossa vain ${r.charts} kuviota`);
      if (h === "#julkinen-talous" && r.charts < 3) fails.push(`${w}px ${h}: yleiskuvassa vain ${r.charts} korttia (taulukko ja kaksi kuviota)`);
      if (h === "#julkinen-talous/velka" && r.charts < 3) fails.push(`${w}px ${h}: aihesivulla vain ${r.charts} kuviota`);
      if (h === "#julkinen-talous/valtionhallinto" && r.charts < 6) fails.push(`${w}px ${h}: sektorisivulla vain ${r.charts} kuviota`);
      if (h === "#reaalitalous") {
        const ids = await p.$$eval("#grTable tr.pick", e => e.map(x => x.dataset.id));
        for (const id of ids) {
          await tap(p, `#grTable tr[data-id="${id}"] th`, fails, `${w}px rivi ${id}`); await p.waitForTimeout(120); await settle(p);
          const n = await p.evaluate(() => document.querySelectorAll("#grCharts svg").length);
          if (!n) fails.push(`${w}px rivi ${id}: ei kuviota`);
          const sw = await p.evaluate(() => document.documentElement.scrollWidth);
          if (sw > w + 1) fails.push(`${w}px rivi ${id}: vaakavieritys ${sw}`);
          if (await p.evaluate(() => !document.getElementById("eraSec").hidden)) {   // erittelysivu: taulukko ja paluu
            const er = await p.evaluate(() => document.querySelectorAll("#eraSec td.hc").length);
            if (er < 3) fails.push(`${w}px rivi ${id}: erittelytaulukko tyhja (${er})`);
            await tap(p, "#eraNav .back", fails, `${w}px rivi ${id}`); await p.waitForTimeout(150); await settle(p);
            if (await p.evaluate(() => document.querySelector("#growthSec .grleft").hidden)) fails.push(`${w}px rivi ${id}: paluu kasvutaulukkoon ei toimi`); }
        }
      }
    }
    // indikaattorin valinta tuo kuvion otsikon näkyviin, ja suora linkki vie samaan kohtaan
    const otsNakyy = () => p.waitForFunction(() => { const h = document.querySelector("#rivB h3"), r = h && h.getBoundingClientRect(); return !!r && r.height > 0 && r.top > 0 && r.bottom < innerHeight; }, null, { timeout: 5000 });
    await p.goto("about:blank"); await p.goto(file); await p.waitForSelector("#hm tr[data-id=rak_luv]", { state: "attached", timeout: 8000 });
    await p.evaluate(() => document.querySelector("#hm tr[data-id=rak_luv] th").click()); await otsNakyy().catch(() => fails.push(`${w}px: valitun indikaattorin kuvio ei tule näkyviin`));
    await p.goto("about:blank"); await p.goto(file + "#suhdanne/rak_luv"); await otsNakyy().catch(() => fails.push(`${w}px: suora linkki indikaattoriin ei vie kuvioon`));
    await p.keyboard.press("Escape"); await p.waitForFunction(() => !document.querySelector("#rivi").open, null, { timeout: 4000 }).catch(() => fails.push(`${w}px: kuvioikkuna ei sulkeudu`));
    // EU: jokainen mittari piirtää kartan, kuvion ja maalistan; BKT:n erät näkyvät vain BKT:n kohdalla
    await p.goto("about:blank"); await p.goto(file + "#eurooppa/fr"); await p.waitForSelector("#euSec .eumet button", { timeout: 8000 });
    const mit = await p.$$eval("#euSec .eumet button", e => e.map(x => x.dataset.m)); if (mit.length < 8) fails.push(`${w}px EU: vain ${mit.length} mittaria`);
    for (const m of mit) { await p.evaluate(m => document.querySelector(`#euSec .eumet [data-m="${m}"]`).click(), m); await p.waitForTimeout(150);
      const x = await p.evaluate(() => ({ kuvio: !!document.querySelector("#euBody svg.euch"), maat: document.querySelectorAll("#euBody .eujr li").length, erat: document.querySelectorAll("#euSec .euera:not([hidden]) .brk .bl").length, sw: document.documentElement.scrollWidth }));
      if (!x.kuvio || (m !== "suhdanne" && x.maat < 20) || x.erat !== (m === "bkt" ? 6 : 0) || x.sw > w + 1) fails.push(`${w}px EU ${m}: ${JSON.stringify(x)}`); }
    // haku ei näytä sarjojen sisäisiä tunnuksia
    await p.keyboard.press("Control+k"); await p.waitForSelector(".kpq", { timeout: 4000 });
    for (const q of ["bkt", "kulutus", "vienti", "tuonti", "investoinnit"]) { await p.fill(".kpq", q);
      const x = await p.$$eval(".kpo", e => e.map(o => o.textContent).filter(s => /_/.test(s))); if (x.length) fails.push(`${w}px haku ${q}: sisäinen tunnus (${x[0]})`); }
    // haku löytää taivutukset, synonyymit, EU-maat ja sivut ilman kuviota
    for (const [q, n] of [["saksa", "Saksa"], ["kunnat", "Kuntahallinto"], ["bruttokansantuote", "BKT"], ["korko", "Ohjauskorot ja Euribor"], ["ennuste", "BKT-ennusteet"], ["menetelmä", "Menetelmä"], ["velka", "Julkinen velka, % BKT:stä"], ["tyottomyys", "Työttömyysaste"]]) { await p.fill(".kpq", q);
      const x = await p.$$eval(".kpo .t", e => e.map(o => o.textContent)); if (!x.includes(n)) fails.push(`${w}px haku ${q}: puuttuu ${n}`); }
    // rahoitusolojen taulukko: rivi avaa osion, jossa sarjan kuvio on (oma kuvio tai osion taulukon parikuvio)
    for (const id of ["euribor3m", "riskilisa"]) {
      await p.goto("about:blank"); await p.goto(file + "#rahoitus"); await p.waitForSelector(`.qcard tr[data-id="${id}"]`, { timeout: 8000 });
      await p.evaluate(id => document.querySelector(`.qcard tr[data-id="${id}"] th`).click(), id);
      await p.waitForSelector(".fcard.flash", { timeout: 4000 }).catch(() => fails.push(`${w}px rahoitus: rivi ${id} ei avaa kuviota`)); }
    // avainluvut: jokainen avaa oman aiheensa tai kuvionsa
    for (const [h, os] of [["#reaalitalous", ["bkt", "tyottomat", "inflaatio", "palkat"]], ["#rahoitus", ["valuutat", "korot", "korot", "riskit"]], ["#julkinen-talous", ["julkisyhteisot", "velka", "julkisyhteisot", "velka"]]]) {
      for (let k = 0; k < os.length; k++) { await p.goto("about:blank"); await p.goto(file + h); await p.waitForSelector("#kpiRow .kpi", { timeout: 8000 });
        await p.evaluate(k => document.querySelectorAll("#kpiRow .kpi")[k].click(), k); await p.waitForTimeout(150);
        const nyt = await p.evaluate(() => location.hash); if (!nyt.endsWith(os[k])) fails.push(`${w}px ${h}: avainluku ${k + 1} avaa ${nyt}, pitäisi ${os[k]}`); } }
    // aihevalikko: julkisen talouden aiheesta toiseen
    await p.goto("about:blank"); await p.goto(file + "#julkinen-talous/velka"); await p.waitForSelector("#charts .aihen button", { timeout: 8000 });
    await p.evaluate(() => [...document.querySelectorAll("#charts .aihen button")].find(b => b.textContent === "Verotulot").click()); await p.waitForTimeout(300);
    if (!/verotulot$/.test(await p.evaluate(() => location.hash))) fails.push(`${w}px aihevalikko ei vaihda aihetta`);
    // hiiri kuvion päällä ja välilehti vaihtuu (esim. selaimen Takaisin): vanhan kuvion pointerleave ei saa kaatua
    for (const h of ["#julkinen-talous", "#julkinen-talous/velka", "#reaalitalous", "#rahoitus"]) {
      await p.goto(file + h); await p.waitForTimeout(500);
      const vis = () => [...document.querySelectorAll("#charts svg rect[fill=transparent], #grCharts svg rect[fill=transparent]")].filter(r => r.getClientRects().length).length;
      const n = await p.evaluate(vis);                                 // kuvioiden hover-alueet (näkyvät)
      for (const k of [...new Set([0, 1, 2, 3].map(j => Math.floor(j * n / 4)))].filter(k => k < n)) {
        if (k) { await p.goto(file + h); await p.waitForTimeout(300); }
        const pt = await p.evaluate(k => { const r = [...document.querySelectorAll("#charts svg rect[fill=transparent], #grCharts svg rect[fill=transparent]")].filter(r => r.getClientRects().length)[k];
          if (!r) return null; r.scrollIntoView({ block: "center" }); const b = r.getBoundingClientRect(); return b.width > 4 && b.height > 4 ? { x: b.x + b.width / 2, y: b.y + b.height / 2 } : null; }, k);
        if (!pt) continue;
        await p.mouse.move(pt.x, pt.y); await p.mouse.move(pt.x + 3, pt.y); await p.waitForTimeout(80);
        const e0 = fails.length; await p.evaluate(() => { location.hash = "#suhdanne"; }); await p.waitForTimeout(300);   // samalla sivulla, ei uutta latausta
        if (fails.length > e0) fails.push(`${w}px ${h}: virhe, kun välilehti vaihtui hiiren ollessa kuvion ${k + 1}/${n} päällä`);
      }
    }
    await p.mouse.move(0, 0);
    // välilehtien omat osoitteet (julkaistu sivu): oikea näkymä ja otsikko, vanhat #-linkit uuteen muotoon, välilehden vaihto ja Takaisin
    if (await p.evaluate(() => document.documentElement.hasAttribute("data-polut"))) {
      const tila = () => p.evaluate(() => ({ os: location.pathname + location.hash, ti: document.title, on: (document.querySelector('#sets a[aria-current="page"]') || {}).textContent || "" }));
      const vrt = async (mista, os, ti, on) => { await p.waitForTimeout(600); const s = await tila(); if (s.os !== os || !s.ti.startsWith(ti) || !s.on.startsWith(on)) fails.push(`${w}px ${mista}: ${JSON.stringify(s)}, odotettu ${os} ${ti}`); };
      for (const [u, os, ti, on] of [["reaalitalous", "/reaalitalous", "Reaalitalous |", "Reaalitalous"], ["julkinen-talous#velka", "/julkinen-talous#velka", "Julkinen talous |", "Julkinen talous"], ["eurooppa", "/eurooppa", "EU-maat |", "EU"],
        ["#rahoitus/luotonanto", "/rahoitus#luotonanto", "Rahoitusmarkkinat |", "Rahoitusmarkkinat"], ["#eurooppa/swe", "/eurooppa#swe", "EU-maat |", "EU"], ["", "/", "Suhdannetilanne", "Suhdanne"]]) { await p.goto("about:blank"); await p.goto(file + u); await vrt("/" + u, os, ti, on); }
      const ala = await p.evaluate(() => { const n = document.querySelector(".alap"); return !!n && n.getClientRects().length > 0 && n.querySelectorAll("a").length === document.querySelectorAll("#sets > a").length; });   // kapealla välilehdet alapalkissa
      if (ala !== (w <= 860)) fails.push(`${w}px: alapalkki ${ala ? "näkyy leveällä" : "puuttuu tai on vajaa"}`);
      await p.click(ala ? ".alap a:nth-of-type(2)" : "#sets a:nth-of-type(2)"); await vrt("välilehden vaihto", "/reaalitalous", "Reaalitalous |", "Reaalitalous");
      await p.goBack(); await vrt("Takaisin", "/", "Suhdannetilanne", "Suhdanne");
    }
    await p.close();
  }));
  await b.close(); srv.close();
  if (fails.length) { console.error("SAVUTESTI EPAONNISTUI:\n" + [...new Set(fails)].join("\n")); process.exit(1); }
  console.log("Savutesti ok");
})();
