# Upottaa clock.jsonin sivupohjaan (sama kasittely kuin pipeline.R:ssa): python3 tools/kokoa_sivu.py [pohja] [data] [ulos]
# Lisaksi Muutokset-osion historia git-lokista (origin/main, jos saatavilla; valinta muutosloki.tsv ja traileri Muutosloki:), jos pohjassa on paikka /*__COMMITS__*/[].
import sys, json, subprocess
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
    r = git("log", ref, "--no-merges", "--date=iso-strict", "--pretty=format:%x1e%H%x1f%ad%x1f%s%x1f%(trailers:key=Muutosloki,valueonly,separator=%x20)", "--numstat")
    if r.returncode: return []
    out = []
    for rec in r.stdout.split("\x1e")[1:]:
        head, *rows = rec.strip("\n").split("\n")
        h, ad, s, tr = (head.split("\x1f", 3) + [""])[:4]; tr = tr.strip()
        t = next((v for k, v in sel.items() if h.startswith(k)), None)
        if t is None and not tr: continue
        txt = t or (tr if tr.lower() not in ("kyllä", "kylla") else "") or s
        rows = [x.split("\t") for x in rows if x.strip()]
        num = lambda v: int(v) if v.isdigit() else 0   # binaaritiedosto: "-"
        out.append({"d": ad, "s": txt, "f": len(rows), "a": sum(num(x[0]) for x in rows), "r": sum(num(x[1]) for x in rows)})
    return out

PH = "/*__COMMITS__*/[]"
if PH in t:
    c = commits(); t = t.replace(PH, json.dumps(c, ensure_ascii=False).replace("</", "<\\/"), 1)
    print(f"Muutoshistoria: {len(c)} committia")
open(ulos, "w", encoding="utf-8").write(t.replace("__DATA__", d, 1))
print("Kirjoitettu", ulos)
