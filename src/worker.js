// Sivu tarjoillaan staattisina tiedostoina (public/). Ajastus kaynnistaa GitHubin paivitysajon,
// koska GitHubin oma ajastus viivastyy ja kytkeytyy pois, jos repoon ei tule committeja 60 paivaan.
// Vaatii salaisuuden GH_TOKEN (fine-grained token, vain tama repo, Actions: Read and write).
const BACKUP = ["35 6 * * mon-fri", "5 11 * * mon-fri"];
const SIVUT = ["/reaalitalous", "/rahoitus", "/julkinen-talous", "/eurooppa"];
// Tietoturvaotsakkeet. CSP on aluksi vain raportoiva (nakyy selaimen konsolissa); Cloudflare Web Analytics vaatii kaksi ulkoista osoitetta
const OTSAKKEET = [
  ["Strict-Transport-Security", "max-age=31536000"], ["X-Content-Type-Options", "nosniff"], ["Referrer-Policy", "strict-origin-when-cross-origin"], ["X-Frame-Options", "SAMEORIGIN"],
  ["Content-Security-Policy-Report-Only", "default-src 'self'; script-src 'self' 'unsafe-inline' https://static.cloudflareinsights.com; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob:; "
    + "font-src 'self' data:; connect-src 'self' https://cloudflareinsights.com; object-src 'none'; base-uri 'self'; form-action 'self'"]];
export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    // yksi osoite: https ja ilman www-etuliitetta
    if (url.hostname === "www.suhdannetilanne.fi" || url.protocol === "http:") {
      url.hostname = "suhdannetilanne.fi"; url.protocol = "https:";
      return Response.redirect(url.toString(), 301);
    }
    // vanhat ja lyhyet osoitteet, isot kirjaimet ja vinoviiva lopussa: ohjaus oikeaan osoitteeseen
    const pieni = url.pathname.toLowerCase().replace(/(.)\/+$/, "$1"), alias = { "/eu": "/eurooppa", "/suhdanne": "/", "/rahoitusmarkkinat": "/rahoitus", "/julkinen": "/julkinen-talous" }[pieni] || (SIVUT.includes(pieni) && pieni !== url.pathname ? pieni : null);
    if (alias) return Response.redirect(url.origin + alias + url.search, 301);
    let res = await env.ASSETS.fetch(request), tila = res.status;
    // tuntematon osoite: oma virhesivu koodilla 404
    if (tila === 404 && !url.pathname.startsWith("/v/") && (request.method === "GET" || request.method === "HEAD")) res = await env.ASSETS.fetch(new Request(url.origin + "/404", { method: request.method }));
    const h = new Headers(res.headers); for (const [k, v] of OTSAKKEET) h.set(k, v);
    if (tila === 404) h.set("Cache-Control", "no-store");
    // v/-tiedostojen nimi vaihtuu sisallon mukana: selain sailyttaa ne pysyvasti; fontti kuukauden
    const aika = url.pathname.startsWith("/v/") ? "public, max-age=31536000, immutable" : url.pathname.startsWith("/fonts/") ? "public, max-age=2592000" : null;
    if (aika && (tila === 200 || tila === 304)) h.set("Cache-Control", aika);
    return new Response([204, 304].includes(tila) ? null : res.body, { status: tila, headers: h });
  },
  async scheduled(event, env, ctx) {
    if (!env.GH_TOKEN) { console.log("GH_TOKEN puuttuu, ajoa ei kaynnistetty"); return; }
    const api = "https://api.github.com/repos/spesola/suhdannetilanne/actions";
    const H = { Authorization: `Bearer ${env.GH_TOKEN}`, Accept: "application/vnd.github+json",
                "X-GitHub-Api-Version": "2022-11-28", "User-Agent": "suhdannetilanne-cron" };
    // varmistusajastus (puoli tuntia paaajastuksen jalkeen): kaynnistaa ajon vain, jos sita ei ole jo kaynnistetty
    if (BACKUP.includes(event.cron)) {
      const since = new Date(event.scheduledTime - 45 * 60e3).toISOString().slice(0, 19) + "Z";
      const r = await fetch(`${api}/workflows/update.yml/runs?per_page=1&created=%3E%3D${since}`, { headers: H });
      if (r.ok) { const j = await r.json(); if (j.total_count > 0) { console.log(`${event.cron}: ajo jo kaynnissa tai tehty`); return; } }
      else console.log(`${event.cron}: ajojen haku ${r.status}`);
    }
    let last = "";
    for (let k = 0; k < 3; k++) {                                       // uusi yritys, jos GitHub ei vastaa heti
      const r = await fetch(`${api}/workflows/update.yml/dispatches`, { method: "POST", headers: H, body: JSON.stringify({ ref: "main" }) });
      console.log(`dispatch ${event.cron} yritys ${k + 1}: ${r.status}`);
      if (r.status === 204) return;
      last = `${r.status}: ${await r.text()}`; await new Promise(ok => setTimeout(ok, 20000));
    }
    throw new Error(`GitHub vastasi ${last}`);
  }
};
