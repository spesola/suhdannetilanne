# Eurooppa-kartan pohja (data/eu_kartta.json) GISCOn maarajoista (EPSG:3035), yksinkertaistettuna SVG-poluiksi.
# Kaytto: curl -s -o /tmp/cntr.json https://gisco-services.ec.europa.eu/distribution/v2/countries/geojson/CNTR_RG_20M_2024_3035.geojson
#        python3 tools/eu_kartta.py /tmp/cntr.json data/eu_kartta.json
import json, sys, numpy as np
src, out = sys.argv[1], sys.argv[2]
g = json.load(open(src))
X0, X1, Y0, Y1 = 2550000, 6600000, 1380000, 5450000   # EPSG:3035 rajaus
SC = 1000.0 / (X1 - X0)                              # viewBox 0..1000 leveys
TOL = 1400                                            # metriä (Douglas-Peucker)
def dp(p, tol):
    if len(p) < 3: return p
    keep = np.zeros(len(p), bool); keep[0] = keep[-1] = True; st = [(0, len(p) - 1)]
    while st:
        a, b = st.pop(); A, B = p[a], p[b]; seg = p[a + 1:b]
        if not len(seg): continue
        d = B - A; n = np.hypot(*d)
        dist = np.abs(d[0] * (seg[:, 1] - A[1]) - d[1] * (seg[:, 0] - A[0])) / n if n else np.hypot(*(seg - A).T)
        i = int(np.argmax(dist))
        if dist[i] > tol: k = a + 1 + i; keep[k] = True; st += [(a, k), (k, b)]
    return p[keep]
def area(p): x, y = p[:, 0], p[:, 1]; return 0.5 * abs(np.dot(x, np.roll(y, 1)) - np.dot(y, np.roll(x, 1)))
res = {}
for f in g['features']:
    cid = f['properties']['CNTR_ID']; geom = f['geometry']
    polys = geom['coordinates'] if geom['type'] == 'MultiPolygon' else [geom['coordinates']]
    d = []
    for poly in polys:
        ring = np.array(poly[0], float)
        c = ring.mean(0)
        if not (X0 - 3e5 < c[0] < X1 + 3e5 and Y0 - 3e5 < c[1] < Y1 + 3e5): continue
        if area(ring) < (4e7 if cid in ("MT", "LU", "CY") else 6e8): continue   # pienet saaret pois, pienet EU-maat mukaan
        r = dp(ring, TOL)
        if len(r) < 4: continue
        pts = [((x - X0) * SC, (Y1 - y) * SC) for x, y in r[:-1]]
        s = "M" + "L".join(f"{x:.1f} {y:.1f}" for x, y in pts) + "Z"
        d.append(s)
    if d: res[cid] = "".join(d)
H = round((Y1 - Y0) * SC)
json.dump({"w": 1000, "h": H, "src": "GISCO, © EuroGeographics", "p": res}, open(out, 'w'), separators=(',', ':'))
print(len(res), 'maata', sum(len(v) for v in res.values()) // 1024, 'kt', 'h', H)
