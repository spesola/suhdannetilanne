# Upottaa clock.jsonin sivupohjaan (sama kasittely kuin pipeline.R:ssa): python3 tools/kokoa_sivu.py [pohja] [data] [ulos]
# Lisaksi Muutokset-osion historia git-lokista (origin/main, jos saatavilla; valinta muutosloki.tsv ja traileri Muutosloki:), jos pohjassa on paikka /*__COMMITS__*/[].
# Julkaisu: python3 tools/kokoa_sivu.py --julkaise public [pohja] [data]
#   Skripti ja data omiin tiedostoihinsa public/v/<nimi>.<tiiviste>.<pääte> (nimi vaihtuu sisällön mukana, joten selain säilyttää ne pysyvästi),
#   välilehdille omat sivut (/reaalitalous jne., otsikot ja kuvaukset pohjan sivut-lohkosta) ja sivustokartta.
#   Edellisen julkaisun v/-tiedostot otetaan mukaan, jotta juuri julkaisun aikana ladattu sivu ei jää ilman niitä. Tyylit jäävät sivuun: niiden viittaukset
#   SVG-liukuväreihin, url(#...), eivät toimi kaikissa selaimissa erillisestä tiedostosta.
import sys, json, subprocess, os, re, hashlib, datetime, urllib.request
JULK = None
if "--julkaise" in sys.argv: i = sys.argv.index("--julkaise"); JULK = sys.argv[i + 1]; del sys.argv[i:i + 2]
OSOITE = "https://suhdannetilanne.fi"
pohja, data, ulos = (sys.argv[1:] + ["clock_template.html", "clock.json", "suhdannetilanne.html"][len(sys.argv) - 1:])[:3]
t = open(pohja, encoding="utf-8").read()
d = open(data, encoding="utf-8").read().rstrip("\n").replace("</", "<\\/")
assert t.count("__DATA__") == 1, "sivupohjassa pitaa olla tasan yksi __DATA__"

def commits():
    """Muutosloki: vain muutosloki.tsv:ssä luetellut commitit tai commitit, joiden viestissä on traileri "Muutosloki: <teksti>"
    ("kyllä" = näytetään otsikkorivi). Teksti tiedostosta tai trailerista korvaa commitin otsikon."""
    git = lambda *a: subprocess.run(["git", *a], capture_output=True, text=True)
    ref = "origin/main" if git("rev-parse", "-q", "--verify", "origin/main").returncode == 0 else "HEAD"
    sel = {}
    try:
        for ln in open("muutosloki.tsv", encoding="utf-8"):
            if ln.strip() and not ln.startswith("#"):
                h, _, t = ln.rstrip("\n").partition("\t"); sel[h.strip()] = t.strip()
    except FileNotFoundError: pass
    r = git("log", ref, "--no-merges", "--date=iso-strict", "--pretty=format:%x1e%H%x1f%ad%x1f%s", "--numstat")
    if r.returncode: return []
    # Muutosloki-rivi mistä tahansa viestin kappaleesta: gitin trailer-haku lukee vain viimeisen kappaleen (Co-Authored-By-rivit)
    b = git("log", ref, "--no-merges", "--pretty=format:%x1e%H%x1f%B")
    mlog = {}
    for rec in b.stdout.split("\x1e")[1:]:
        h, _, body = rec.partition("\x1f")
        v = " ".join(ln.split(":", 1)[1].strip() for ln in body.splitlines() if ln.startswith("Muutosloki:"))
        if v: mlog[h.strip()] = v
    out = []
    for rec in r.stdout.split("\x1e")[1:]:
        head, *rows = rec.strip("\n").split("\n")
        h, ad, s = (head.split("\x1f", 2) + [""])[:3]; tr = mlog.get(h, "")
        t = next((v for k, v in sel.items() if h.startswith(k)), None)
        if t == "-" or (t is None and not tr): continue   # "-": trailerista huolimatta ei näytetä (esim. peruttu muutos)
        txt = t or (tr if tr.lower() not in ("kyllä", "kylla") else "") or s
        rows = [x.split("\t") for x in rows if x.strip()]
        num = lambda v: int(v) if v.isdigit() else 0   # binaaritiedosto: "-"
        out.append({"d": ad, "s": txt, "f": len(rows), "a": sum(num(x[0]) for x in rows), "r": sum(num(x[1]) for x in rows)})
    return out

PH = "/*__COMMITS__*/[]"
if PH in t:
    c = commits(); t = t.replace(PH, json.dumps(c, ensure_ascii=False).replace("</", "<\\/"), 1)
    print(f"Muutoshistoria: {len(c)} committia")

EI_SIVUA = """<!doctype html>
<html lang="fi"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><meta name="robots" content="noindex">
<title>Sivua ei löytynyt | Suhdannetilanne</title><link rel="icon" type="image/svg+xml" href="/favicon.svg">
<style>@font-face { font-family: "Manrope"; src: url("/fonts/manrope-latin.woff2") format("woff2"); font-weight: 200 800; font-display: swap; }
body { margin: 0; min-height: 100vh; background: #fbfbfc; color: #161b22; font: 400 1rem/1.6 Manrope, system-ui, sans-serif; } main { max-width: 560px; margin: 0 auto; padding: 18vh 24px 48px; }
h1 { font-size: 1.5rem; font-weight: 600; margin: 0 0 8px; } p { color: #6b7380; margin: 0 0 24px; } ul { list-style: none; margin: 0; padding: 0; } li { border-top: 1px solid #e3e6ea; }
a { display: block; padding: 12px 0; color: inherit; text-decoration: none; } a:hover, a:focus-visible { text-decoration: underline; }</style></head>
<body><main><h1>Sivua ei löytynyt</h1><p>Osoitteessa ei ole sivua. Tarkista osoite tai siirry jollekin näistä.</p><ul><li><a href="/">Suhdanne (etusivu)</a></li>"""

def julkaise(t, kansio):
    os.makedirs(f"{kansio}/v", exist_ok=True)
    def v(nimi, paate, sis):
        b = sis.encode("utf-8"); n = f"v/{nimi}.{hashlib.sha256(b).hexdigest()[:12]}.{paate}"
        open(f"{kansio}/{n}", "wb").write(b); return n
    suurin = lambda tag: max(re.finditer(rf"<{tag}>(.*?)</{tag}>", t, re.S), key=lambda m: len(m[1]))
    dn = v("data", "json", open(data, encoding="utf-8").read().rstrip("\n"))
    m = suurin("script"); jn = v("sivu", "js", m[1])
    # julkaisun hetkellä uusi skripti voi puuttua osalta palvelimista (404): kuusi uutta yritystä noin 20 sekunnin aikana
    uusi = "(function y(k,s){setTimeout(function(){var e=document.createElement('script');e.src=s+'?y='+k;if(k<6)e.onerror=function(){y(k+1,s)};document.body.appendChild(e)},k*1000)})(1,this.src)"
    t = t[:m.start()] + f'<script src="{jn}" onerror="{uusi}"></script>' + t[m.end():]
    t = t.replace("__DATA__", json.dumps({"lahde": dn}), 1)
    r1 = lambda t, a, b: t.replace(a, b, 1) if t.count(a) == 1 else sys.exit(f"sivupohjassa pitaa olla tasan yksi {a}")
    t = r1(t, '<html lang="fi">', '<html lang="fi" data-polut>')
    t = r1(t, '<link rel="canonical"', f'<link rel="preload" href="{dn}" as="fetch" type="application/json" crossorigin>\n<link rel="preload" href="{jn}" as="script">\n<link rel="canonical"')
    sivut = json.loads(re.search(r'<script id="sivut" type="application/json">(.*?)</script>', t, re.S)[1])
    esc = lambda s: s.replace("&", "&amp;").replace('"', "&quot;").replace("<", "&lt;")
    open(f"{kansio}/index.html", "w", encoding="utf-8").write(t)
    for polku, s in sivut.items():
        u, o, k = f"{OSOITE}/{polku}", esc(s["otsikko"] + " | Suhdannetilanne"), esc(s["kuvaus"]); x = t
        for a, b in [(r"<title>.*?</title>", f"<title>{o}</title>"), (r'<meta name="description" content=".*?">', f'<meta name="description" content="{k}">'),
                     (r'<link rel="canonical" href=".*?">', f'<link rel="canonical" href="{u}">'), (r'<meta property="og:url" content=".*?">', f'<meta property="og:url" content="{u}">'),
                     (r'<meta property="og:title" content=".*?">', f'<meta property="og:title" content="{o}">'), (r'<meta property="og:description" content=".*?">', f'<meta property="og:description" content="{k}">'),
                     (r'(<h1 [^>]*id="sivuH">).*?</h1>', f'<h1 class="vh" id="sivuH">{esc(s["otsikko"])}</h1>')]:
            x, n = re.subn(a, lambda _: b, x, count=1); assert n == 1, a
        open(f"{kansio}/{polku}.html", "w", encoding="utf-8").write(x)
    # tuntematon osoite: Worker palauttaa tämän koodilla 404
    open(f"{kansio}/404.html", "w", encoding="utf-8").write(EI_SIVUA + "".join(f'<li><a href="/{p}">{esc(s["otsikko"])}</a></li>' for p, s in sivut.items()) + "</ul></main></body></html>\n")
    pv = datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%d")
    open(f"{kansio}/sitemap.xml", "w", encoding="utf-8").write('<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
        + "".join(f"<url><loc>{OSOITE}/{p}</loc><lastmod>{pv}</lastmod><changefreq>daily</changefreq></url>" for p in ["", *sivut]) + "</urlset>\n")
    try:
        hae = lambda u: urllib.request.urlopen(urllib.request.Request(u, headers={"User-Agent": "suhdannetilanne-julkaisu"}), timeout=30).read()
        for n in sorted(set(re.findall(r"v/[a-z]+\.[0-9a-f]{12}\.(?:json|js)", hae(OSOITE + "/").decode("utf-8")))):
            if not os.path.exists(f"{kansio}/{n}"): b = hae(f"{OSOITE}/{n}"); open(f"{kansio}/{n}", "wb").write(b); print("Edellisen julkaisun tiedosto", n)
    except Exception as e: print("Edellisen julkaisun tiedostoja ei saatu:", e)
    print("Julkaisu koottu:", kansio, jn, dn)

if JULK: julkaise(t, JULK)
else:
    open(ulos, "w", encoding="utf-8").write(t.replace("__DATA__", d, 1))
    print("Kirjoitettu", ulos)
