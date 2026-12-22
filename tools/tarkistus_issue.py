#!/usr/bin/env python3
"""Ajon tarkistushuomiot GitHub-issueksi: avaa tai päivittää yhden issuen, sulkee sen kun huomioita ei ole.
Käyttö työnkulussa (GH_TOKEN, RUN_URL, OUTCOME ympäristössä):
  python3 tools/tarkistus_issue.py huomiot   # putken ajon jälkeen (public/clock.json tai clock.json)
  python3 tools/tarkistus_issue.py valvonta  # puuttuva päivitysajo (julkaistu clock.json yli 26 h vanha)
"""
import json, os, subprocess, sys, urllib.request, datetime as dt
from zoneinfo import ZoneInfo

MODE = sys.argv[1] if len(sys.argv) > 1 else "huomiot"
LABEL = {"huomiot": "tarkistus", "valvonta": "valvonta"}[MODE]
TITLE = {"huomiot": "Datan tarkistus: huomioita", "valvonta": "Päivitysajo puuttuu"}[MODE]
RUN = os.environ.get("RUN_URL", "")

def gh(*a, inp=None):
    r = subprocess.run(["gh", *a], input=inp, capture_output=True, text=True)
    if r.returncode: print(r.stderr, file=sys.stderr)
    return r.stdout

def problems():
    if MODE == "valvonta":
        req = urllib.request.Request("https://suhdannetilanne.fi/clock.json", headers={"User-Agent": "suhdannetilanne-valvonta"})
        try:
            with urllib.request.urlopen(req, timeout=60) as f: g = json.load(f)["meta"]["generated"]
        except Exception as e:
            return [f"Julkaistun datan haku epäonnistui ({e}). Tarkista, että sivu vastaa."]
        t = dt.datetime.strptime(g, "%Y-%m-%dT%H:%M:%S%z"); age = (dt.datetime.now(dt.timezone.utc) - t).total_seconds() / 3600
        return [] if age <= 26 else [f"Sivun data on päivitetty viimeksi {t.astimezone(ZoneInfo('Europe/Helsinki')).strftime('%d.%m.%Y klo %H.%M')} ({age:.0f} tuntia sitten). "
                                     "Tarkista Cloudflare Workerin loki (ajastus ja GH_TOKEN) ja Actions-ajot."]
    f = next((p for p in ("public/clock.json", "clock.json") if os.path.exists(p)), None)
    checks = json.load(open(f)).get("meta", {}).get("checks", []) if f else []
    if isinstance(checks, str): checks = [checks]   # R kirjoittaa yhden huomion merkkijonona
    if os.environ.get("OUTCOME") == "failure" and not checks:
        checks = ["Putki päättyi virheeseen ilman tarkistushuomioita: katso Aja putki -vaiheen loki."]
    if f is None: checks = ["Ajo ei tuottanut clock.json-tiedostoa."] + checks
    return checks

P = problems()
gh("label", "create", LABEL, "--color", "d93f0b", "--force")
cur = json.loads(gh("issue", "list", "--label", LABEL, "--state", "open", "--json", "number,body", "--limit", "1") or "[]")
lst = "\n".join(f"- {x}" for x in P)
body = f"{lst}\n\nAjo: {RUN}\n\nIssue sulkeutuu automaattisesti, kun huomioita ei enää ole."
if P:
    if not cur:
        gh("issue", "create", "--title", TITLE, "--label", LABEL, "--body-file", "-", inp=body); print("avattu")
    elif lst not in cur[0]["body"]:   # vain muuttunut lista kommentoidaan (kommentista tulee ilmoitus, muokkauksesta ei)
        n = str(cur[0]["number"]); gh("issue", "edit", n, "--body-file", "-", inp=body)
        gh("issue", "comment", n, "--body-file", "-", inp=f"Huomiot muuttuivat:\n\n{lst}\n\nAjo: {RUN}"); print("päivitetty")
    else: print("ennallaan")
elif cur:
    gh("issue", "close", str(cur[0]["number"]), "--comment", f"Ei huomioita. Ajo: {RUN}"); print("suljettu")
else: print("ok")
