import itertools
import sys
from pathlib import Path

import numpy as np
import matplotlib.pyplot as plt
from matplotlib.colors import to_rgb, to_hex
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch, Rectangle

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import figur_stili as fs

AD = "Figure1"
NO = 1
GEN = fs.GENISLIK_TAM_MM
YUK = 131.0
ANKETLER = ["gyka", "tsa", "typa"]
RQ = ["rq1", "rq2", "rq3", "rq4", "rq5"]
RQ_ANKET = {
    "gyka": ["rq1", "rq2", "rq3", "rq4", "rq5"],
    "tsa": ["rq1", "rq2", "rq4", "rq5"],
    "typa": ["rq1", "rq2", "rq5"],
}
ANAHTAR = {
    "gyka": {"n": "A0.primary.n_couples", "h": "A0.primary.n_households", "u": "J1.n_discordant.gyka.shift_000", "j0": "J0.n_couples.gyka", "t1": "T1.gyka.all.n_couples"},
    "tsa": {"n": "A1.tsa.n_couples", "h": "A1.tsa.n_households", "u": "J1.n_discordant.tsa.shift_000", "j0": "J0.n_couples.tsa", "t1": "T1.tsa.all.n_couples"},
    "typa": {"n": "A1.typa.n_couples", "h": "A1.typa.n_households", "u": "J1.n_discordant.typa.shift_000", "j0": "J0.n_couples.typa", "t1": "T1.typa.all.n_couples"},
}
TYPA_KENDISI = "M1.beta.typa_respondent"

X = {"anket": (2.0, 30.0), "cift": (36.0, 33.0), "boy_kilo": (73.0, 33.0), "maddeler": (110.0, 38.0), "rq": (152.0, 26.0)}
SUTUNLAR = ["anket", "cift", "boy_kilo", "maddeler", "rq"]
SERIT_H = 22.0
SERIT_ARA = 2.5
BANT_Y0, BANT_H = 1.0, 45.0
SERIT_UST = 122.0
BLOKLAR = [(2.0, 50.0), (52.0, 40.0), (92.0, 40.0), (132.0, 46.0)]
MM_PT = 0.3528
SATIR = 1.22
BASLIK_PUNTO = 9.5


def e(yol):
    return fs.et("figurler.figure1." + yol)


def karistir(renk, oran, zemin="#FFFFFF"):
    a = np.array(to_rgb(renk))
    b = np.array(to_rgb(zemin))
    return to_hex(b + (a - b) * oran)


def soluk():
    return karistir(fs.RENK["ink"], 0.62)


def parlaklik(h):
    c = np.array(to_rgb(h))
    c = np.where(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055) ** 2.4)
    return 0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2]


def kontrast(a, b):
    la, lb = sorted([parlaklik(a), parlaklik(b)])
    return (lb + 0.05) / (la + 0.05)


def yazi_rengi(zemin):
    return "white" if kontrast(zemin, "#FFFFFF") >= kontrast(zemin, fs.RENK["ink"]) else fs.RENK["ink"]


def yukseklik(metin, punto):
    return (metin.count("\n") + 1) * punto * MM_PT * SATIR


def yaz(ax, x, y, metin, punto=None, agirlik="normal", ha="left", va="top", renk=None, **kw):
    punto = punto or fs.PUNTO["not"]
    return ax.text(x, y, metin, fontsize=punto, fontweight=agirlik, ha=ha, va=va, color=renk or fs.RENK["ink"], linespacing=SATIR, **kw)


def sirali_yaz(ax, x, y, parcalar, ara=0.9):
    for metin, punto, agirlik, renk in parcalar:
        yaz(ax, x, y, metin, punto, agirlik, renk=renk)
        y -= yukseklik(metin, punto) + ara
    return y


def kutu(ax, x, y, w, h, fc, ec, lw=0.8, r=1.3, ls="-", z=2):
    p = FancyBboxPatch((x, y), w, h, boxstyle=f"round,pad=0,rounding_size={r}", fc=fc, ec=ec, lw=lw, ls=ls, zorder=z)
    ax.add_patch(p)
    return p


def ok(ax, x0, y0, x1, y1, renk, lw=1.0, olcek=7.0, z=3):
    ax.add_patch(FancyArrowPatch((x0, y0), (x1, y1), arrowstyle="-|>", mutation_scale=olcek, lw=lw, color=renk, shrinkA=0, shrinkB=0, zorder=z))


def rozet(ax, x, y, metin, fc, ec, tc, boy=4.2, ls="-", lw=0.7):
    kutu(ax, x, y, boy, boy, fc, ec, lw=lw, r=0.8, ls=ls, z=4)
    yaz(ax, x + boy / 2, y + boy / 2 - 0.05, metin, fs.PUNTO["not"], "medium", ha="center", va="center", renk=tc, zorder=5)


def serit_tepeleri():
    return {an: SERIT_UST - i * (SERIT_H + SERIT_ARA) for i, an in enumerate(ANKETLER)}


def basliklar(ax):
    for s in SUTUNLAR:
        x, w = X[s]
        yaz(ax, x + (1.6 if s != "anket" else 0.0), SERIT_UST + 1.3, e(f"sutunlar.{s}"), fs.PUNTO["eksen"], fs.AGIRLIK["vurgu"], va="bottom")


def anket_seridi(ax, an, yt, n):
    r = fs.RENK
    ton = r["survey"][an]
    acik = karistir(ton, 0.13)
    kenar = karistir(ton, 0.85)
    x, w = X["anket"]
    kutu(ax, x, yt - SERIT_H, w, SERIT_H, acik, ton, lw=1.0)
    ust_h = max(yukseklik(e(f"anket_baslik.{k}"), BASLIK_PUNTO) for k in ANKETLER) + 2.4
    ax.add_patch(FancyBboxPatch((x, yt - ust_h), w, ust_h, boxstyle="round,pad=0,rounding_size=1.3", fc=ton, ec=ton, lw=1.0, zorder=3))
    ax.add_patch(Rectangle((x, yt - ust_h), w, 1.6, fc=ton, ec="none", zorder=3))
    tc = yazi_rengi(ton)
    baslik = e(f"anket_baslik.{an}")
    assert baslik.replace("\n", " ") == fs.et(f"ortak.anketler.{an}")
    yaz(ax, x + 2.0, yt - ust_h / 2, baslik, BASLIK_PUNTO, fs.AGIRLIK["panel"], va="center", renk=tc, zorder=4)
    ax.plot([x + w - 4.0], [yt - ust_h / 2], ls="none", marker=fs.ISARET[an], ms=fs.ISARET_BOYU["ana"] + 0.6, mfc="white", mec=r["ink"], mew=0.6, zorder=5)
    yaz(ax, x + 2.0, yt - ust_h - 2.0, e(f"anket_alt.{an}"), fs.PUNTO["seri_etiketi"], fs.AGIRLIK["vurgu"])

    for s in SUTUNLAR[1:]:
        sx, sw = X[s]
        kutu(ax, sx, yt - SERIT_H, sw, SERIT_H, karistir(ton, 0.07), kenar, lw=0.8)
    orta = yt - SERIT_H / 2
    for a, b in zip(SUTUNLAR[:-1], SUTUNLAR[1:]):
        x0 = X[a][0] + X[a][1] + 0.5
        x1 = X[b][0] - 0.5
        ok(ax, x0, orta, x1, orta, ton)

    ink = r["ink"]
    cx = X["cift"][0] + 2.0
    sirali_yaz(ax, cx, yt - 2.0, [
        (e("cift_satiri").format(n=n["n"]), 9.0, fs.AGIRLIK["panel"], ink),
        (e("hane_satiri").format(h=n["h"]), fs.PUNTO["not"], "normal", ink),
        (e(f"yas.{an}"), fs.PUNTO["not"], "normal", ink),
        (e("uyumsuz_satiri").format(u=n["u"]), fs.PUNTO["not"], "normal", ink),
    ], ara=1.1)

    bx = X["boy_kilo"][0] + 2.0
    parca = [(e(f"boy_kilo.{an}"), fs.PUNTO["not"], "normal", ink)]
    if an == "typa":
        parca.append((e("typa_kendisi").format(n=n["kendisi"]), fs.PUNTO["not"], "normal", ink))
    sirali_yaz(ax, bx, yt - 2.0, parca, ara=1.4)

    mx = X["maddeler"][0] + 2.0
    y = yt - 2.0
    if an == "gyka":
        renk = r["deprivation"]["deprived"]
        metin = e("ogun.var")
        th = yukseklik(metin, fs.PUNTO["not"]) + 1.2
        zemin = karistir(renk, 0.24)
        kutu(ax, mx - 0.6, y - th, X["maddeler"][1] - 2.8, th, zemin, renk, lw=1.1, r=1.0, z=4)
        yaz(ax, mx + 0.4, y - th / 2, metin, fs.PUNTO["not"], fs.AGIRLIK["vurgu"], va="center", renk=yazi_rengi(zemin), zorder=5)
        y -= th + 1.3
        sirali_yaz(ax, mx, y, [(e("besin.gyka"), fs.PUNTO["not"], "normal", ink)])
    else:
        besin_renk = ink if an == "tsa" else soluk()
        sirali_yaz(ax, mx, y, [(e("ogun.yok"), fs.PUNTO["not"], "normal", soluk()), (e(f"besin.{an}"), fs.PUNTO["not"], "normal", besin_renk)], ara=1.3)

    rx, rw = X["rq"]
    boy = 4.2
    ara = (rw - 2 * 1.2 - 5 * boy) / 4
    for i, q in enumerate(RQ):
        x0 = rx + 1.2 + i * (boy + ara)
        etiket = q[-1]
        if q in RQ_ANKET[an]:
            rozet(ax, x0, yt - 2.0 - boy, etiket, ton, r["ink"], yazi_rengi(ton), boy=boy, lw=0.5)
        else:
            rozet(ax, x0, yt - 2.0 - boy, etiket, "white", karistir(r["ink"], 0.35), karistir(r["ink"], 0.45), boy=boy, ls=(0, (1.6, 1.0)), lw=0.6)
    yaz(ax, rx + 1.2, yt - 2.0 - boy - 1.8, e(f"rq_not.{an}"), fs.PUNTO["not"])


def bant(ax):
    r = fs.RENK
    ink = r["ink"]
    kutu(ax, 2.0, BANT_Y0, 176.0, BANT_H, "white", ink, lw=fs.CIZGI["cerceve"], r=1.3, z=1)
    for x, _ in BLOKLAR[1:]:
        ax.plot([x, x], [BANT_Y0 + 3.0, BANT_Y0 + BANT_H - 3.0], color=r["grid"], lw=0.8, zorder=2)
    ust = BANT_Y0 + BANT_H - 2.5
    t = "tanim."
    basliklar_ = [e(t + "fark_baslik"), e(t + "uyumsuz_baslik"), e(t + "gelir_baslik"), e(t + "rq_baslik")]
    for (x, _), b in zip(BLOKLAR, basliklar_):
        yaz(ax, x + 2.5, ust, b, fs.PUNTO["eksen"], fs.AGIRLIK["vurgu"])

    x0 = BLOKLAR[0][0]
    yaz(ax, x0 + 2.5, ust - 4.0, e(t + "fark_metin"))
    ey = 18.5
    xh, xw = x0 + 13.0, x0 + 33.0
    ax.add_patch(FancyArrowPatch((x0 + 4.0, ey), (x0 + 44.0, ey), arrowstyle="-|>", mutation_scale=5.5, lw=0.7, color=ink, shrinkA=0, shrinkB=0, zorder=3))
    ax.plot([xh], [ey], ls="none", marker=fs.ISARET["husband"], ms=fs.ISARET_BOYU["ana"] + 0.6, mfc=r["husband"], mec=ink, mew=fs.CIZGI["isaret_kenar"], zorder=5)
    ax.plot([xw], [ey], ls="none", marker=fs.ISARET["wife"], ms=fs.ISARET_BOYU["ana"] + 0.8, mfc=r["wife"], mec=ink, mew=fs.CIZGI["isaret_kenar"], zorder=5)
    yaz(ax, xh, ey - 2.6, fs.et("ortak.es.husband"), ha="center")
    yaz(ax, xw, ey - 2.6, fs.et("ortak.es.wife"), ha="center")
    ok(ax, xh + 1.2, ey + 4.6, xw - 1.2, ey + 4.6, r["difference"], lw=1.3, olcek=7.5)
    yaz(ax, (xh + xw) / 2, ey + 5.3, "D", fs.PUNTO["seri_etiketi"], fs.AGIRLIK["panel"], ha="center", va="bottom", renk=r["difference"])
    yaz(ax, x0 + 2.5, 11.6, e(t + "fark_formul"), agirlik=fs.AGIRLIK["vurgu"], renk=r["difference"])
    yaz(ax, x0 + 2.5, 7.4, e(t + "fark_isaret"))

    x0 = BLOKLAR[1][0]
    cw, ch = 12.0, 7.0
    gx, gy = x0 + 15.0, 32.0
    yaz(ax, gx + cw, 37.6, e(t + "uyumsuz_koca"), agirlik=fs.AGIRLIK["vurgu"], ha="center", va="bottom")
    yaz(ax, gx + cw / 2, 33.6, e(t + "obez"), ha="center", va="bottom")
    yaz(ax, gx + 1.5 * cw, 33.6, e(t + "obez_degil"), ha="center", va="bottom")
    yaz(ax, gx - 1.2, 33.6, e(t + "uyumsuz_kadin"), agirlik=fs.AGIRLIK["vurgu"], ha="right", va="bottom")
    yaz(ax, gx - 1.2, gy - ch / 2, e(t + "obez"), ha="right", va="center")
    yaz(ax, gx - 1.2, gy - 1.5 * ch, e(t + "obez_degil"), ha="right", va="center")
    kadin_renk = r["wife"]
    koca_renk = r["husband"]
    koca_zemin = koca_renk
    hucre = [
        (0, 0, e(t + "hucre_ikisi"), "white", karistir(ink, 0.35), ink, 0.6),
        (1, 0, e(t + "hucre_kadin"), kadin_renk, kadin_renk, yazi_rengi(kadin_renk), 0.9),
        (0, 1, e(t + "hucre_koca"), koca_zemin, koca_renk, yazi_rengi(koca_zemin), 0.9),
        (1, 1, e(t + "hucre_yok"), "white", karistir(ink, 0.35), ink, 0.6),
    ]
    for c, rr, metin, fc, ec, tc, lw in hucre:
        hx = gx + c * cw
        hy = gy - (rr + 1) * ch
        ax.add_patch(Rectangle((hx, hy), cw, ch, fc=fc, ec=ec, lw=lw, zorder=4 if lw > 0.6 else 3))
        yaz(ax, hx + cw / 2, hy + ch / 2, metin, ha="center", va="center", renk=tc, zorder=5)
    yaz(ax, x0 + 2.5, 15.8, e(t + "uyumsuz_metin"))

    x0, bw = BLOKLAR[2]
    yaz(ax, x0 + 2.5, ust - 4.0, e(t + "gelir_metin"))
    rampa = r["income"]
    bx0, bx1, by, bh = x0 + 3.0, x0 + bw - 3.0, 15.0, 5.0
    dw = (bx1 - bx0) / len(rampa)
    for i, renk in enumerate(rampa):
        ax.add_patch(Rectangle((bx0 + i * dw, by), dw, bh, fc=renk, ec="white", lw=0.4, zorder=3))
        yaz(ax, bx0 + (i + 0.5) * dw, by + bh / 2, fs.et(f"ortak.gelir.beslik_kisa.q{i + 1}"), ha="center", va="center", renk=yazi_rengi(renk), zorder=4)
    ax.add_patch(Rectangle((bx0, by), bx1 - bx0, bh, fc="none", ec=ink, lw=0.5, zorder=4))
    yaz(ax, (bx0 + bx1) / 2, by + bh + 1.0, e(t + "gelir_dilim"), ha="center", va="bottom")
    yaz(ax, bx0, by - 1.2, e(t + "gelir_alt"), ha="left")
    yaz(ax, bx1, by - 1.2, e(t + "gelir_ust"), ha="right")

    x0 = BLOKLAR[3][0]
    y = ust - 4.0
    for q in RQ:
        rozet(ax, x0 + 2.5, y - 4.2, q[-1], r["grid"], karistir(ink, 0.5), ink, lw=0.5)
        yaz(ax, x0 + 8.6, y + 0.1, e("rq_adlari." + q))
        y -= 7.3


class Esleme:
    def __init__(self):
        self.satirlar = []

    def ekle(self, parca, metin, tur, anahtar="", alan="", yuvarlak="", etiket=""):
        self.satirlar.append({"figure": AD, "part": parca, "text": metin, "source_type": tur, "sayilar_key": anahtar, "field": alan, "sayilar_rounded": yuvarlak, "label_path": etiket})
        return metin


def sayilar_oku(es):
    s = fs.sayilar()
    n = {}

    def al(parca, anahtar, alan="value"):
        k = s[anahtar]
        metin = fs.sayi(k[alan], 0)
        yuv = k.get("rounded", "") if alan == "value" else ""
        if alan == "value" and yuv != metin:
            raise AssertionError(f"{anahtar}: {metin} ile sayilar.json {yuv} farklı")
        return es.ekle(parca, metin, "sayilar.json", anahtar, alan, yuv)

    for an in ANKETLER:
        a = ANAHTAR[an]
        n[an] = {"n": al("sekil;son", a["n"]), "h": al("sekil;son", a["h"]), "u": al("sekil;son", a["u"])}
    n["typa"]["kendisi"] = al("sekil;son", TYPA_KENDISI, "n")
    es.ekle("sekil;son", "30 kg/m²", "etiketler.json", "", "", "", "ortak.terimler.obezite")
    es.ekle("sekil", "18+", "etiketler.json", "", "", "", "figurler.figure1.yas.gyka; figurler.figure1.yas.tsa")
    es.ekle("sekil", "50+", "etiketler.json", "", "", "", "figurler.figure1.yas.typa")
    es.ekle("sekil", "1–5", "etiketler.json", "", "", "", "figurler.figure1.tanim.gelir_dilim; ortak.gelir.beslik_kisa")
    es.ekle("sekil", "RQ1–RQ5", "etiketler.json", "", "", "", "figurler.figure1.rq_adlari")
    return n


def tutarlilik(n):
    s = fs.sayilar()
    k = 0
    for an in ANKETLER:
        a = ANAHTAR[an]
        assert s[a["n"]]["value"] == s[a["j0"]]["value"] == s[a["t1"]]["value"]
        assert s[a["u"]]["value"] < s[a["n"]]["value"] and s[a["h"]]["value"] <= s[a["n"]]["value"]
        k += 2
    assert s[TYPA_KENDISI]["n"] == s["M0.fig3c_beta.typa_respondent"]["n"]
    assert s[TYPA_KENDISI]["n"] < s[ANAHTAR["typa"]["n"]]["value"]
    k += 2
    sayimlar = []
    for an in ANKETLER:
        sayimlar += [int(v.replace(",", "")) for v in n[an].values()]
    for a, b in itertools.combinations(sayimlar, 2):
        if 1 <= abs(a - b) <= 19:
            raise AssertionError(f"Figure 1: iki açık sayının farkı 1–19 ({a}, {b})")
        k += 1
    return k


def altyazi(n, es):
    ay = "figurler.figure1.altyazi."
    metin = " ".join([
        fs.et(ay + "baslik"),
        fs.et(ay + "govde"),
        fs.et(ay + "son").format(
            n_gyka=n["gyka"]["n"], h_gyka=n["gyka"]["h"], n_tsa=n["tsa"]["n"], h_tsa=n["tsa"]["h"],
            n_typa=n["typa"]["n"], h_typa=n["typa"]["h"], u_gyka=n["gyka"]["u"], u_tsa=n["tsa"]["u"], u_typa=n["typa"]["u"],
            n_typa_kendisi=n["typa"]["kendisi"]),
    ])
    return f"**Figure {NO}.** " + metin


def ciz():
    fs.stil_kur()
    es = Esleme()
    n = sayilar_oku(es)
    n_tutarlilik = tutarlilik(n)
    with fs.font_uyari_kaydi() as kutu_:
        fig = plt.figure(figsize=(GEN * fs.MM, YUK * fs.MM))
        ax = fig.add_axes([0, 0, 1, 1])
        ax.set_xlim(0, GEN)
        ax.set_ylim(0, YUK)
        ax.set_axis_off()
        basliklar(ax)
        tepe = serit_tepeleri()
        for an in ANKETLER:
            anket_seridi(ax, an, tepe[an], n[an])
        bant(ax)
        yollar = fs.kaydet(fig, AD)
    denetim = fs.figur_denetimi(fig, yollar, kutu_)
    plt.close(fig)
    metin = altyazi(n, es)
    fs.ALTYAZI_KLASORU.mkdir(parents=True, exist_ok=True)
    (fs.ALTYAZI_KLASORU / f"{AD.lower()}.md").write_text(metin + "\n", encoding="utf-8")
    denetim["veri_tutarliligi"] = n_tutarlilik
    return {"ad": AD, "no": NO, "yollar": yollar, "denetim": denetim, "esleme": es.satirlar, "altyazi": metin, "boyut_mm": (GEN, YUK)}
