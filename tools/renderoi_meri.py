#!/usr/bin/env python3
"""Renderöi etusivun maiseman merikuvat (kuvat/meri-<vaihe>.webp).

Pitkän valotuksen merikuva: taivas, ohut horisontti ja tyyni vesi, joka peilaa
taivasta ja tummuu etualaa kohti. Valo tulee vaiheen auringon suunnasta, joten
kuva ei ole vaakasuunnassa tasainen. Horisontti on 52 %:ssa kuvan korkeudesta
(sivupohja kohdistaa sen trenditasoon).

Käyttö: python3 tools/renderoi_meri.py [kohdehakemisto]   (oletus kuvat/)
"""
import sys
import numpy as np
from PIL import Image

W, H = 2560, 1600
HZ = 0.52            # horisontin korkeus kuvan korkeudesta
SEED = 7

# Vaiheiden sävyt (sRGB). sky: taivas ylhäältä horisonttiin (osuus 0..1 taivaan korkeudesta),
# band: kapea kirkas kaista horisontin yllä, glow: valonlähteen hehku, x: valonlähteen paikka (osuus leveydestä),
# deep: veden tummin sävy etualalla, line: horisonttiviiva.
VAIHEET = {
    "rec": dict(  # aamu: violetti yläosa, persikka horisontti, valo vasemmalla keskellä
        sky=[(0, "7a6c88"), (.35, "a48ea6"), (.7, "d4b8bc"), (.9, "f2cdb6"), (1, "fbd2b2")],
        band="e8806c", glow="ffd9b8", x=.46, gw=.30, gs=.45, line="7a4e52", deep="2a2836", dsat=.55, wash="f3a890", ws=.7, haze=.5, tint="e2c8c0"),
    "up": dict(  # päivä: sininen yläosa, vaalea utuinen horisontti
        sky=[(0, "557aa3"), (.35, "7f9dbb"), (.7, "b9cad8"), (.9, "e2e8ea"), (1, "f6f4ec")],
        band="fbf3e2", glow="fffaf0", x=.58, gw=.40, gs=.22, line="7d8a93", deep="22323e", dsat=.6, wash="eef0ea", ws=.25, haze=.35, tint="cfd8dc"),
    "turn": dict(  # ilta: harmaa yläosa, kermainen taivas, oranssi kaista (Ovan kuvan rakenne)
        sky=[(0, "7c7e84"), (.35, "a49d95"), (.7, "d2c3a6"), (.9, "f0d6a0"), (1, "f7c98a")],
        band="d8704e", glow="ffe3b0", x=.68, gw=.28, gs=.55, line="6e4038", deep="1c2026", dsat=.5, wash="eea060", ws=.85, haze=.6, tint="e4cbb9"),
    "down": dict(  # yö: tumma yläosa, kylmä hämärä, kapea punertava rako horisontissa
        sky=[(0, "161b27"), (.35, "2f3542"), (.65, "585c64"), (.9, "a09484"), (1, "c29a7c")],
        band="b86a50", glow="e6e2dc", x=.78, gw=.22, gs=.30, line="2e2422", deep="0d0f13", dsat=.45, wash="a08070", ws=.5, haze=.55, tint="c8bcb4"),
}


def hx(c):
    return np.array([int(c[i:i + 2], 16) for i in (0, 2, 4)], float) / 255


def lin(c):   # sRGB -> lineaarinen
    return np.where(c <= .04045, c / 12.92, ((c + .055) / 1.055) ** 2.4)


def srgb(c):
    c = np.clip(c, 0, 1)
    return np.where(c <= .0031308, c * 12.92, 1.055 * c ** (1 / 2.4) - .055)


def box(a, r, axis):
    """Laatikkosumennus säteellä r yhden akselin suunnassa (reunat toistetaan)."""
    if r < 1:
        return a
    pad = [(0, 0)] * a.ndim
    pad[axis] = (r + 1, r)
    p = np.pad(a, pad, mode="edge")
    c = np.cumsum(p, axis=axis)
    n = a.shape[axis]
    hi = np.take(c, np.arange(2 * r + 1, 2 * r + 1 + n), axis=axis)
    lo = np.take(c, np.arange(0, n), axis=axis)
    return (hi - lo) / (2 * r + 1)


def blur(a, rx, ry, k=3):
    for _ in range(k):
        a = box(a, int(rx), 1)
        a = box(a, int(ry), 0)
    return a


def smoothstep(e0, e1, x):
    t = np.clip((x - e0) / (e1 - e0), 0, 1)
    return t * t * (3 - 2 * t)


def renderoi(v, rng):
    hz = int(H * HZ)
    x = (np.arange(W) + .5) / W
    # taivas: pystyprofiili horisonttia kohti, s = 0 ylhäällä, 1 horisontissa
    s = (np.arange(hz) + .5) / hz
    ks = np.array([k for k, _ in v["sky"]])
    cs = np.array([lin(hx(c)) for _, c in v["sky"]])
    prof = np.stack([np.interp(s, ks, cs[:, i]) for i in range(3)], -1)
    sky = np.repeat(prof[:, None, :], W, 1)

    # valonlähteen hehku: leveä vaakasuunnassa, litteä, voimakkain horisontin lähellä
    d = 1 - s[:, None]                                  # etäisyys horisontista (0..1)
    gx = np.exp(-((x[None, :] - v["x"]) / v["gw"]) ** 2)
    g = gx * np.exp(-d / .25) * v["gs"]
    sky = sky * (1 - .25 * g[..., None]) + lin(hx(v["glow"])) * g[..., None] * .9
    # vastakkainen reuna hieman tummempi: valo ei ole tasainen
    side = 1 - .45 * (1 - np.exp(-((x - v["x"]) / .55) ** 2))
    sky *= (side[None, :] ** (.6 + .8 * d))[..., None]

    # lämmin huntu horisontin yllä
    wsh = (np.exp(-(1 - s) / .12) * v["ws"])[:, None] * (.35 + .65 * np.exp(-((x - v["x"]) / .42) ** 2))[None, :]
    sky = sky * (1 - wsh[..., None]) + lin(hx(v["wash"])) * wsh[..., None]
    # kirkas kaista horisontin yllä, kapenee reunoilla
    band = np.exp(-((1 - s) / .045) ** 2)[:, None] * (.3 + .7 * np.exp(-((x - v["x"]) / .38) ** 2))[None, :]
    bc = lin(hx(v["band"]))
    sky = sky * (1 - .8 * band[..., None]) + bc * band[..., None] * .95

    # hento rakenne: pitkän valotuksen sumeat pilviharsot (pitkiä vaakasuunnassa, loivasti vinossa)
    n = rng.standard_normal((H // 8, W // 8))
    n = blur(n, 40, 2)
    n = np.array(Image.fromarray(n.astype(np.float32)).resize((W, H), Image.BICUBIC))[:hz]
    yy = np.arange(hz)[:, None]
    shear = (yy * .0 + (np.arange(W)[None, :] - W * v["x"]) * .06).astype(int)   # loiva vinous valonlähdettä kohti
    rows = np.clip(yy + shear, 0, hz - 1)
    n = n[rows, np.arange(W)[None, :]]
    n = n / (np.abs(n).max() + 1e-9)
    amp = .07 * smoothstep(.15, .75, s)[:, None] * (1 - band)
    sky *= (1 + amp * n)[..., None]

    # vesi peilaa taivasta ilman horisontin utua: utu on kaukana, se ei heijastu (vesi erottuu taivaasta kirkkaampana)
    sky_r = sky.copy()
    # tumma utuvyö horisontin yllä (Ovan kuvat): taivas tummuu kapeana vyönä horisonttia kohti
    hm = np.exp(-(1 - s) / .03)[:, None, None]
    sky = sky * (1 - v["haze"] * hm) + lin(hx(v["line"])) * (v["haze"] * .25) * hm

    # horisonttiviiva: ohut, hieman tummempi (kaukainen rantaviiva tai aaltojen reuna)
    lc = lin(hx(v["line"]))
    for dy, a in ((-3, .15), (-2, .45), (-1, .8), (0, .9), (1, .55), (2, .2)):
        r = hz - 1 + dy
        if 0 <= r < hz:
            sky[r] = sky[r] * (1 - a) + lc * a

    # vesi: taivaan peilikuva, joka sumenee ja tummuu etualaa kohti (Fresnel)
    wh = H - hz
    t = (np.arange(wh) + .5) / wh                     # 0 horisontissa, 1 alareunassa
    # peilattu rivi: etualalla heijastuu korkeampi taivas; perspektiivi puristaa horisontin lähellä
    src = np.clip((hz - 1 - t * wh * 1.05).astype(int), 0, hz - 1)
    refl = sky_r[src].copy()
    # sumennus kasvaa etualaa kohti: kerrostetaan kaksi sumennustasoa
    b1 = blur(refl, 8, 3, 2)
    b2 = blur(refl, 30, 18, 3)
    m = smoothstep(0, .5, t)[:, None, None]
    refl = b1 * (1 - m) + b2 * m
    fres = .92 * np.exp(-t / .55) + .06
    deep = lin(hx(v["deep"]))
    # heijastuksen valokeila: etualalla kirkkain valonlähteen kohdalla, toinen reuna tumma
    keila = (.15 + .85 * np.exp(-((x - v["x"]) / (v["gw"] * 1.6)) ** 2))[None, :]
    k = fres[:, None] * (1 - smoothstep(.03, .6, t)[:, None] * (1 - keila))
    gray = refl.mean(-1, keepdims=True)
    refl = gray + (refl - gray) * (1 - (1 - v["dsat"]) * smoothstep(.1, .8, t)[:, None, None])
    # veden oma sävy: heijastus tummempana ja lämpimämpänä kuin taivas (Ovan kuvat), voimakkaimmin keskivedessä
    tm = smoothstep(0, .12, t)[:, None, None]
    refl = refl * (1 - tm + tm * lin(hx(v["tint"])))
    water = refl * k[..., None] + deep * (1 - k[..., None])
    # hyvin hento pitkä aaltorakenne vain horisontin lähellä
    wn = blur(rng.standard_normal((wh, W)), 120, 1, 2)
    wn /= np.abs(wn).max() + 1e-9
    water *= (1 + .05 * wn * np.exp(-t / .08)[:, None])[..., None]
    # pitkän valotuksen vaakajuovat koko vedessä
    wj = blur(rng.standard_normal((wh // 5, W // 8)), 40, 0, 2)
    wj = np.array(Image.fromarray(wj.astype(np.float32)).resize((W, wh), Image.BICUBIC))
    wj /= np.abs(wj).max() + 1e-9
    water *= (1 + .1 * wj * (1 - .5 * t)[:, None])[..., None]

    img = np.concatenate([sky, water], 0)
    # pieni vinjetti
    vy = (np.arange(H) / H - .5)[:, None]
    vx = (x - .5)[None, :]
    img *= (1 - .18 * (vx ** 2 * 1.2 + vy ** 2 * .8))[..., None]
    out = srgb(img)
    # filmirae: hienojakoinen, valoisuuteen painottuva
    gr = rng.standard_normal((H, W, 1)) * .016 + rng.standard_normal((H, W, 3)) * .004
    out = np.clip(out + gr, 0, 1)
    return Image.fromarray((out * 255 + .5).astype(np.uint8))


def main():
    kohde = sys.argv[1] if len(sys.argv) > 1 else "kuvat"
    for q, v in VAIHEET.items():
        rng = np.random.default_rng(SEED)
        im = renderoi(v, rng)
        p = f"{kohde}/meri-{q}.webp"
        im.save(p, quality=82, method=6)
        print("kirjoitettu", p)


if __name__ == "__main__":
    main()
