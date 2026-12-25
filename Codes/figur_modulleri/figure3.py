import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.patheffects as pe
from matplotlib.lines import Line2D
from matplotlib.patches import Rectangle
from matplotlib.ticker import MultipleLocator, FixedLocator
from matplotlib.transforms import blended_transform_factory

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import figur_stili as fs
import figur_denetim as fd

AD = "Figure3"
NO = 3
GEN = fs.GENISLIK_TAM_MM
YUK = 186.0
GOSTERGELER = ["meat", "fruit", "veg"]
CSV_GOSTERGE = {"meat": "Meat, chicken, or fish less than once a week", "fruit": "Fruit every day", "veg": "Vegetables or salad every day"}
GRUPLAR = ["all", "not_deprived", "deprived"]
CSV_GRUP = {"all": "All couples", "not_deprived": "Not deprived", "deprived": "Deprived"}
SAYILAR_GRUP = {"all": "diff", "not_deprived": "diff_nondeprived", "deprived": "diff_deprived"}
C_DUZEN = [
    ("satir", "primary", 1, "gyka_primary", "gyka", "Primary model"),
    ("baslik", "who_typa"),
    ("satir", "typa_all", 2, "typa_all", "typa", fs.et("ortak.anketler.typa") + ", all couples"),
    ("satir", "typa_respondent", 3, "typa_respondent", "typa", "answered for themselves"),
    ("baslik", "rounding"),
    ("satir", "heaped", 4, "no_heaped_weight", "gyka", "ending in 0 or 5"),
    ("baslik", "who_indirect"),
    ("satir", "husband_not_working", 5, "indirect_husband_not_working", "gyka", "Husband not working"),
    ("satir", "identical", 6, "indirect_nonidentical_food", "gyka", "Identical answers"),
    ("baslik", "postpartum"),
    ("satir", "infant", 7, "no_infant", "gyka", "infant"),
]
D_ANKETLER = ["gyka", "tsa"]
D_HAM_ANKET = {"gyka": "GYKA 2025", "tsa": "TSA 2022"}
D_CSV_ANKET = {"gyka": fs.et("ortak.anketler.gyka"), "tsa": fs.et("ortak.anketler.tsa")}
D_SATIRLAR = ["kardes", "hic_evlenmemis", "es_hanede"]
D_SATIR_Y = {"kardes": 2, "hic_evlenmemis": 1, "es_hanede": 0}
D_SATIR_ADI = {"kardes": "sister_brother_pairs_never_married", "hic_evlenmemis": "never_married_adults", "es_hanede": "adults_living_with_a_spouse"}
D_CINSIYET = ["women", "men"]
D_CINSIYET_RENK = {"women": "wife", "men": "husband"}
D_DY = {"women": 0.17, "men": -0.17}
D_K0_TERIM = {"women": "slope_R_sister", "men": "slope_R_brother"}
D_A4_GRUP = {"hic_evlenmemis": "never_married", "es_hanede": "spouse_in_household"}
D_VERI_ADI = "K0_A4_fig3d_slopes_age_18_34.csv"
D_XLIM = (-3.6, 4.0)
CI = "95% CI, household-clustered"
BANT_ZEMIN = "#F1F2F5"
ACIK_CIZGI_KENAR = "#7D7398"


def e(yol):
    return fs.et("figurler.figure3." + yol)


def d_anahtar(an, satir, cins):
    if satir == "kardes":
        return f"K0.{an}.sister_brother_18_34.{D_K0_TERIM[cins]}"
    return f"A4.{an}.income_age_18_34.{D_A4_GRUP[satir]}.{cins}"


def sayim(x):
    v = pd.to_numeric(pd.Series([x]), errors="coerce").iloc[0]
    if pd.isna(v):
        raise AssertionError(f"Figure 3(d): sayım gösterilmiyor ya da boş: {x}")
    return int(v)


def d_verisi_yaz():
    k0 = pd.read_csv(fs.KOK / "Results" / "Supplementary" / "K0_separate_slopes.csv")
    a4 = pd.read_csv(fs.KOK / "Results" / "Supplementary" / "A4_all_adults_slopes.csv", dtype={"n_women": str, "n_men": str})
    satirlar = []
    for an in D_ANKETLER:
        for satir in D_SATIRLAR:
            for cins in D_CINSIYET:
                if satir == "kardes":
                    r = k0[(k0.survey == D_HAM_ANKET[an]) & (k0["sample"] == "sister_brother_18_34") & (k0.term == D_K0_TERIM[cins])]
                    assert len(r) == 1
                    r = r.iloc[0]
                    tah, alt, ust, se, tur, n, nh = r.estimate, r.lower, r.upper, r.se, r.interval_type, r.n_pairs, r.n_households
                    birim, sira = "pairs", "ranked among the sister–brother pairs"
                    kisi = "sisters" if cins == "women" else "brothers"
                else:
                    r = a4[(a4.survey == an) & (a4.exposure == "income_age_18_34") & (a4.group == D_A4_GRUP[satir]) & (a4.outcome == cins)]
                    assert len(r) == 1
                    r = r.iloc[0]
                    tah, alt, ust, se, tur, n, nh = r.estimate, r.ci_lower, r.ci_upper, r.se, r.ci_type, r.n_adults, r.n_households
                    birim, sira = "adults", "ranked among all adults of the survey"
                    kisi = cins
                satirlar.append({"survey": D_CSV_ANKET[an], "row": D_SATIR_ADI[satir], "sex": cins, "persons": kisi, "outcome": "BMI",
                                 "exposure": "household income rank", "income_rank": sira, "estimate_kg_m2": tah, "se": se,
                                 "ci_lower": alt, "ci_upper": ust, "interval_type": tur, "n": sayim(n), "n_unit": birim,
                                 "n_households": sayim(nh), "sayilar_key": d_anahtar(an, satir, cins)})
    d = pd.DataFrame(satirlar)
    d.to_csv(fs.VERI_KLASORU / D_VERI_ADI, index=False, encoding="utf-8")
    return d


def veriler():
    v = fs.VERI_KLASORU
    a = pd.read_csv(v / "C0_figure3a_income_decile_levels.csv")
    b = pd.read_csv(v / "C0_figure3b_difference_by_deprivation.csv")
    c = pd.read_csv(v / "M_fig3c_primary_slope_checks.csv")
    d_verisi_yaz()
    d = pd.read_csv(v / D_VERI_ADI)
    et_satiri = a.indicator == CSV_GOSTERGE["meat"]
    if not (a.loc[et_satiri, "n_couples"].isna().all() and a.loc[et_satiri, "n_households"].isna().all()):
        raise AssertionError("Figure 3(a): et göstergesinin ondalık sayıları figür verisinde açık")
    a_n = a[~et_satiri]
    for ad, t, kol in [("(a)", a_n, "n_couples"), ("(b)", b, "n_couples"), ("(c)", c, "n_couples"), ("(d)", d, "n"), ("(d)", d, "n_households")]:
        if not (t[kol] >= 20).all():
            raise AssertionError(f"Figure 3{ad}: {kol} içinde 20'den küçük hücre var")
    for ad, t, kol in [("(a)", a_n, "n_households"), ("(c)", c, "n_households")]:
        dolu = t[kol].dropna()
        if not (dolu >= 20).all():
            raise AssertionError(f"Figure 3{ad}: {kol} içinde 20'den küçük hücre var")
    for ad, t, kol in [("(a)", a, "ci_type"), ("(b)", b, "ci_type"), ("(c)", c, "interval_type"), ("(d)", d, "interval_type")]:
        if set(t[kol]) != {CI}:
            raise AssertionError(f"Figure 3{ad}: aralık türü beklenenden farklı")
    for g in GOSTERGELER:
        t = a[a.indicator == CSV_GOSTERGE[g]].sort_values("income_decile")
        assert list(t.income_decile) == list(range(1, 11))
        assert np.allclose(100 * (t.wife_proportion - t.husband_proportion), t.difference_percentage_points, atol=1e-9)
    for sat in C_DUZEN:
        if sat[0] == "satir":
            assert sat[5] in c[c.order == sat[2]].check.iloc[0]
    return a, b, c, d


def tutarlilik(a, b, c, d):
    s = fs.sayilar()
    n = 0
    for g in GOSTERGELER:
        for es in ["wife", "husband"]:
            for dek in [1, 10]:
                k = s[f"C0.{g}.{es}_level.d{dek}"]
                sat = a[(a.indicator == CSV_GOSTERGE[g]) & (a.income_decile == dek)].iloc[0]
                assert abs(k["estimate"] - sat[f"{es}_proportion"]) < 1e-9 and abs(k["lower"] - sat[f"{es}_ci_low"]) < 1e-9 and abs(k["upper"] - sat[f"{es}_ci_high"]) < 1e-9
                if g == "meat":
                    assert k.get("n") is None and pd.isna(sat.n_couples)
                else:
                    assert k["n"] == sat.n_couples
                n += 1
        for gr in GRUPLAR:
            k = s[f"C0.{g}.{SAYILAR_GRUP[gr]}"]
            sat = b[(b.indicator == CSV_GOSTERGE[g]) & (b.group == CSV_GRUP[gr])].iloc[0]
            assert abs(k["estimate"] - sat.difference_percentage_points) < 1e-9 and abs(k["lower"] - sat.ci_low) < 1e-9 and abs(k["upper"] - sat.ci_high) < 1e-9
            assert k["n"] == sat.n_couples
            n += 1
    for sat in C_DUZEN:
        if sat[0] != "satir":
            continue
        k = s[f"M0.fig3c_beta.{sat[3]}"]
        r = c[c.order == sat[2]].iloc[0]
        assert abs(k["estimate"] - r.beta) < 1e-9 and abs(k["lower"] - r.ci_lower) < 1e-9 and abs(k["upper"] - r.ci_upper) < 1e-9
        assert k["n"] == r.n_couples
        n += 1
    assert len(d) == len(D_ANKETLER) * len(D_SATIRLAR) * len(D_CINSIYET)
    for _, r in d.iterrows():
        k = s[r.sayilar_key]
        assert abs(k["estimate"] - r.estimate_kg_m2) < 1e-9 and abs(k["lower"] - r.ci_lower) < 1e-9 and abs(k["upper"] - r.ci_upper) < 1e-9
        assert abs(k["se"] - r.se) < 1e-9 and k["interval_type"] == r.interval_type == CI
        assert k["n"] == r.n and k["n_households"] == r.n_households
        assert D_XLIM[0] < r.ci_lower and r.ci_upper < D_XLIM[1]
        n += 1
    return n


def panel_a(eks, a):
    r = fs.RENK
    for j, g in enumerate(GOSTERGELER):
        ax = eks[j]
        t = a[a.indicator == CSV_GOSTERGE[g]].sort_values("income_decile")
        for k, dx in [("husband", 0.14), ("wife", -0.14)]:
            x = t.income_decile.values + dx
            ax.vlines(x, 100 * t[f"{k}_ci_low"], 100 * t[f"{k}_ci_high"], color=r[k], lw=0.9, zorder=3)
            ax.plot(x, 100 * t[f"{k}_proportion"], color=r[k], lw=1.25, ls=fs.CIZGI_TIPI[k], marker=fs.ISARET[k], ms=fs.ISARET_BOYU["kucuk"], mfc=r[k], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
        ax.text(0.035, 0.955, e(f"a_gostergeler.{g}"), transform=ax.transAxes, ha="left", va="top", fontsize=fs.PUNTO["seri_etiketi"], fontweight=fs.AGIRLIK["vurgu"], linespacing=1.05)
        ax.set_xlim(0.4, 10.6)
        ax.set_ylim(5, 76)
        ax.xaxis.set_major_locator(FixedLocator(range(1, 11)))
        ax.set_xticklabels([fs.sayi(k, 0) for k in range(1, 11)])
        ax.tick_params(axis="x", pad=3.0)
        fs.gelir_cipleri(ax, fs.gelir_rampasi(10))
        ax.yaxis.set_major_locator(MultipleLocator(10))
        ax.yaxis.set_major_formatter(fs.eksen_bicimi(0))
        ax.set_xlabel(e("a_x"), labelpad=3.5)
        if j == 0:
            ax.set_ylabel(e("a_y"))
        else:
            ax.tick_params(axis="y", labelleft=False)
    h = [Line2D([], [], color=r[k], lw=1.25, ls=fs.CIZGI_TIPI[k], marker=fs.ISARET[k], ms=fs.ISARET_BOYU["kucuk"], mfc=r[k], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for k in ["wife", "husband"]]
    eks[1].legend(h, [e("a_lejant.wife"), e("a_lejant.husband")], loc="lower right", handlelength=2.4, borderaxespad=0.4, labelspacing=0.3)


def b_y(i, s):
    return -(i * 4.6 + s)


def panel_b(fig, ax, b):
    r = fs.RENK
    renk = {"all": r["difference"], "not_deprived": r["deprivation"]["not_deprived"], "deprived": r["deprivation"]["deprived"]}
    isaret = {"all": fs.ISARET["all_couples"], "not_deprived": fs.ISARET["not_deprived"], "deprived": fs.ISARET["deprived"]}
    karma = blended_transform_factory(ax.transAxes, ax.transData)
    bant = BANT_ZEMIN
    etiketler = {}
    for i, g in enumerate(GOSTERGELER):
        if i % 2 == 0:
            ax.axhspan(b_y(i, 3) - 0.5, b_y(i, 0) + 0.5, color=bant, lw=0, zorder=0)
        ax.plot([0, 0], [b_y(i, 3) - 0.5, b_y(i, 1) + 0.5], color=r["zero"], lw=fs.CIZGI["sifir"], zorder=2, solid_capstyle="butt")
        ax.text(0.02, b_y(i, 0), e(f"b_gostergeler.{g}"), transform=karma, ha="left", va="center", fontsize=fs.PUNTO["not"], fontweight=fs.AGIRLIK["vurgu"], zorder=5,
                bbox=dict(boxstyle="square,pad=0.12", fc=bant if i % 2 == 0 else r["zemin"], ec="none"))
        for s, gr in enumerate(GRUPLAR, start=1):
            sat = b[(b.indicator == CSV_GOSTERGE[g]) & (b.group == CSV_GRUP[gr])].iloc[0]
            y = b_y(i, s)
            cizgi = ax.plot([sat.ci_low, sat.ci_high], [y, y], color=renk[gr], lw=fs.CIZGI["aralik"] + 0.3, solid_capstyle="butt", zorder=3)[0]
            if gr == "not_deprived":
                cizgi.set_path_effects([pe.Stroke(linewidth=fs.CIZGI["aralik"] + 1.0, foreground=ACIK_CIZGI_KENAR), pe.Normal()])
            ax.plot([sat.difference_percentage_points], [y], ls="none", marker=isaret[gr], ms=fs.ISARET_BOYU["ana"], mfc=renk[gr], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
            if i == 0:
                etiketler[gr] = ax.text(sat.ci_high + 0.14, y, e(f"b_gruplar.{gr}"), fontsize=fs.PUNTO["not"], ha="left", va="center", color=r["ink"])
    ax.set_xlim(-0.9, 5.1)
    ax.set_ylim(b_y(2, 3) - 0.6, b_y(0, 0) + 0.6)
    ax.set_yticks([])
    ax.xaxis.set_major_locator(MultipleLocator(1))
    ax.xaxis.set_major_formatter(fs.eksen_bicimi(0))
    ax.set_xlabel(e("b_x"))
    ciz = fig.canvas.get_renderer()
    ters = ax.transData.inverted()
    sag = max(ters.transform((etiketler[gr].get_window_extent(ciz).x1, 0))[0] for gr in ["not_deprived", "deprived"])
    xb = sag + 0.14
    y1, y2 = b_y(0, 2) + 0.32, b_y(0, 3) - 0.32
    ax.plot([xb, xb], [y1, y2], color=r["ink"], lw=0.6, zorder=3, solid_capstyle="butt")
    for yy in [y1, y2]:
        ax.plot([xb - 0.07, xb], [yy, yy], color=r["ink"], lw=0.6, zorder=3, solid_capstyle="butt")
    ax.text(xb + 0.12, (y1 + y2) / 2, e("b_parantez"), fontsize=fs.PUNTO["not"], ha="left", va="center", color=r["ink"], linespacing=1.0)


def c_konumlar():
    y = 0.0
    konum = []
    for sat in C_DUZEN:
        if sat[0] == "baslik" and konum:
            y -= 0.35
        konum.append(y)
        y -= 1.0
    return konum


def panel_c(fig, ax, c, etiket_x_mm):
    r = fs.RENK
    ton = {"gyka": r["survey"]["gyka"], "typa": r["survey"]["typa"]}
    karma = blended_transform_factory(fig.transFigure, ax.transData)
    konum = c_konumlar()
    ax.axvline(0, color=r["zero"], lw=fs.CIZGI["sifir"], zorder=2)
    b0 = c[c.order == 1].iloc[0].beta
    ax.axvline(b0, color=r["difference"], lw=0.8, ls=fs.CIZGI_TIPI["kaydirma"], zorder=2)
    sag_mm = (ax.get_position().x1) * GEN
    for sat, y in zip(C_DUZEN, konum):
        if sat[0] == "baslik":
            fig.text(etiket_x_mm / GEN, y, e(f"c_gruplar.{sat[1]}"), transform=karma, ha="left", va="center", fontsize=fs.PUNTO["not"], fontweight=fs.AGIRLIK["vurgu"], color=r["ink"], linespacing=0.95)
            continue
        _, anahtar, sira, _, anket, _ = sat
        rr = c[c.order == sira].iloc[0]
        ana = anahtar == "primary"
        if ana:
            ax.add_patch(Rectangle(((etiket_x_mm - 1.2) / GEN, y - 0.5), (sag_mm - etiket_x_mm + 1.2) / GEN, 1.0, transform=karma, color=r["difference"], alpha=0.10, lw=0, zorder=0, clip_on=False))
        girinti = 0.0 if ana else 2.0
        fig.text((etiket_x_mm + girinti) / GEN, y, e(f"c_satirlar.{anahtar}"), transform=karma, ha="left", va="center", fontsize=fs.PUNTO["not"], fontweight=fs.AGIRLIK["vurgu"] if ana else fs.AGIRLIK["metin"], color=r["ink"], linespacing=0.95)
        ax.plot([rr.ci_lower, rr.ci_upper], [y, y], color=ton[anket], lw=fs.CIZGI["aralik"] + (0.5 if ana else 0.2), solid_capstyle="butt", zorder=3)
        ax.plot([rr.beta], [y], ls="none", marker=fs.ISARET[anket], ms=fs.ISARET_BOYU["ana"] + (0.6 if ana else 0.0), mfc=ton[anket], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
    ax.set_ylim(konum[-1] - 0.6, konum[0] + 0.6)
    ax.set_yticks([])
    ax.set_xlim(-4.5, 0.35)
    ax.xaxis.set_major_locator(MultipleLocator(1))
    ax.xaxis.set_major_formatter(fs.eksen_bicimi(0))
    ax.set_xlabel(e("c_x"))


def panel_d(fig, eks, d, etiket_x_mm, yuk_mm):
    r = fs.RENK
    for ax, an in zip(eks, D_ANKETLER):
        ax.axvline(0, color=r["zero"], lw=fs.CIZGI["sifir"], zorder=2)
        for satir in D_SATIRLAR:
            y0 = D_SATIR_Y[satir]
            if y0 % 2 == 0:
                ax.axhspan(y0 - 0.5, y0 + 0.5, color=r["grid"], alpha=0.5, lw=0, zorder=0)
            for cins in D_CINSIYET:
                s = d[(d.survey == D_CSV_ANKET[an]) & (d.row == D_SATIR_ADI[satir]) & (d.sex == cins)].iloc[0]
                renk = r[D_CINSIYET_RENK[cins]]
                y = y0 + D_DY[cins]
                ax.plot([s.ci_lower, s.ci_upper], [y, y], color=renk, lw=fs.CIZGI["aralik"] + 0.1, solid_capstyle="butt", zorder=3)
                ax.plot([s.estimate_kg_m2], [y], ls="none", marker=fs.ISARET[D_CINSIYET_RENK[cins]], ms=fs.ISARET_BOYU["ana"] - 0.2, mfc=renk, mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
        ax.set_xlim(*D_XLIM)
        ax.set_ylim(-0.5, 2.5)
        ax.set_yticks([])
        ax.xaxis.set_major_locator(MultipleLocator(1))
        ax.xaxis.set_major_formatter(fs.eksen_bicimi(0))
        p = ax.get_position()
        fig.text(p.x0, p.y1 + 1.3 / yuk_mm, e(f"d_anketler.{an}"), ha="left", va="bottom", fontsize=fs.PUNTO["seri_etiketi"], fontweight=fs.AGIRLIK["vurgu"], color=r["ink"])
    assert abs(eks[0].get_position().width - eks[1].get_position().width) < 1e-9 and eks[0].get_xlim() == eks[1].get_xlim()
    p0, p1 = eks[0].get_position(), eks[1].get_position()
    fig.text((p0.x0 + p1.x1) / 2, p0.y0 - 6.6 / yuk_mm, e("d_x"), ha="center", va="top", fontsize=fs.PUNTO["eksen"], color=r["ink"])
    h = [Line2D([], [], color=r[D_CINSIYET_RENK[c]], lw=fs.CIZGI["aralik"] + 0.1, marker=fs.ISARET[D_CINSIYET_RENK[c]], ms=fs.ISARET_BOYU["ana"] - 0.2, mfc=r[D_CINSIYET_RENK[c]], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for c in D_CINSIYET]
    fig.legend(h, [e(f"d_seriler.{c}") for c in D_CINSIYET], loc="lower right", bbox_to_anchor=(p1.x1, p1.y1 + 0.9 / yuk_mm), ncol=2, handlelength=2.0,
               borderaxespad=0.0, borderpad=0.0, columnspacing=1.4, handletextpad=0.5, frameon=False)
    karma = blended_transform_factory(fig.transFigure, eks[0].transData)
    for satir in D_SATIRLAR:
        fig.text(etiket_x_mm / GEN, D_SATIR_Y[satir], e(f"d_satirlar.{satir}"), transform=karma, ha="left", va="center", fontsize=fs.PUNTO["not"], color=r["ink"], linespacing=0.95)


class Esleme:
    def __init__(self):
        self.satirlar = []

    def ekle(self, parca, metin, tur, anahtar="", alan="", yuvarlak="", etiket=""):
        self.satirlar.append({"figure": AD, "part": parca, "text": metin, "source_type": tur, "sayilar_key": anahtar, "field": alan, "sayilar_rounded": yuvarlak, "label_path": etiket})
        return metin


def altyazi(a, c):
    s = fs.sayilar()
    es = Esleme()
    ay = "figurler.figure3.altyazi."
    csv_a = "figur_verileri/C0_figure3a_income_decile_levels.csv"

    def n_anahtar(parca, anahtar, alan="n"):
        k = s[anahtar]
        metin = fs.sayi(k[alan], 0)
        yuv = k.get("rounded", "") if alan == "value" else ""
        if yuv and yuv != metin:
            raise AssertionError(f"{anahtar}: {metin} ile sayilar.json {yuv} farklı")
        return es.ekle(parca, metin, "sayilar.json", anahtar, alan, yuv)

    d1 = re.search(r"\((.*)\)", fs.et("ortak.gelir.ondalik.d1")).group(1)
    d10 = re.search(r"\((.*)\)", fs.et("ortak.gelir.ondalik.d10")).group(1)
    es.ekle("a", d1, "etiketler.json", "", "", "", "ortak.gelir.ondalik.d1")
    es.ekle("a", d10, "etiketler.json", "", "", "", "ortak.gelir.ondalik.d10")

    meyve = a[a.indicator == CSV_GOSTERGE["fruit"]].sort_values("income_decile")
    sebze = a[a.indicator == CSV_GOSTERGE["veg"]].sort_values("income_decile")
    assert list(meyve.n_couples) == list(sebze.n_couples)
    assert int(meyve.n_couples.sum()) == s["C0.fruit.n_pairs"]["value"] == s["C0.veg.n_pairs"]["value"]
    assert a[a.indicator == CSV_GOSTERGE["meat"]].n_couples.isna().all()
    assert s["C0.meat.n_pairs"]["value"] == s["C0.n_couples"]["value"] - s["C0.meat.excluded_pairs"]["value"]
    dekil = []
    for _, r in meyve.iterrows():
        dk = int(r.income_decile)
        if dk in (1, 10):
            dekil.append(n_anahtar("son", f"C0.fruit.wife_level.d{dk}"))
        else:
            dekil.append(es.ekle("son", fs.sayi(r.n_couples, 0), csv_a, "", f"n_couples; decile {dk}; {CSV_GOSTERGE['fruit']}"))
    n_vej = n_anahtar("son", "C0.meat.excluded_pairs", "value")
    assert s["C0.meat.excluded_pairs"]["value"] == s["C0.fruit.n_pairs"]["value"] - s["C0.meat.n_pairs"]["value"]

    nb = {}
    for g in ["fruit", "meat"]:
        for gr in GRUPLAR:
            nb[(g, gr)] = n_anahtar("son", f"C0.{g}.{SAYILAR_GRUP[gr]}")
    for gr in GRUPLAR:
        assert s[f"C0.fruit.{SAYILAR_GRUP[gr]}"]["n"] == s[f"C0.veg.{SAYILAR_GRUP[gr]}"]["n"]

    nc = []
    for sat in C_DUZEN:
        if sat[0] == "satir":
            nc.append(n_anahtar("son", f"M0.fig3c_beta.{sat[3]}"))
    nd = {}
    for an, ek in [("gyka", "g"), ("tsa", "t")]:
        nd[f"n_d_k{ek}"] = n_anahtar("son", d_anahtar(an, "kardes", "women"))
        nd[f"h_d_k{ek}"] = n_anahtar("son", d_anahtar(an, "kardes", "women"), "n_households")
        nd[f"n_d_h{ek}"] = n_anahtar("son", d_anahtar(an, "hic_evlenmemis", "women"))
        nd[f"n_d_e{ek}"] = n_anahtar("son", d_anahtar(an, "es_hanede", "women"))
        for satir in D_SATIRLAR:
            for alan in ["n", "n_households"]:
                assert len({s[d_anahtar(an, satir, c)][alan] for c in D_CINSIYET}) == 1
        assert s[f"A4.{an}.income_age_18_34.never_married_minus_spouse_in_household.women"]["n"] == s[d_anahtar(an, "hic_evlenmemis", "women")]["n"] + s[d_anahtar(an, "es_hanede", "women")]["n"]
    def deger_anahtar(parca, anahtar, alan, nd=1):
        k = s[anahtar]
        if k.get(alan) is None:
            raise AssertionError(f"{anahtar}: {alan} boş ya da gösterilmiyor")
        metin = fs.sayi(k[alan], nd)
        if metin != k["rounded"]:
            raise AssertionError(f"{anahtar}: {metin} ile sayilar.json {k['rounded']} farklı")
        return es.ekle(parca, metin, "sayilar.json", anahtar, alan, k["rounded"])

    m5 = {
        "m5_yas_kadin": deger_anahtar("c", "M5.husband_not_working.mean_age_wife", "value"),
        "m5_yas_koca": deger_anahtar("c", "M5.husband_not_working.mean_age_husband", "value"),
        "m5_50": deger_anahtar("c", "M5.husband_not_working.share_both_50_plus", "percent"),
    }
    assert s["M5.husband_not_working.mean_age_wife"]["n"] == s["M0.fig3c_beta.indirect_husband_not_working"]["n"]
    db = "A4.descriptive_18_34."
    dd = {
        "d_eb_hk": deger_anahtar("d", db + "gyka.never_married.women.parent_in_household", "percent"),
        "d_eb_he": deger_anahtar("d", db + "gyka.never_married.men.parent_in_household", "percent"),
        "d_eb_ek": deger_anahtar("d", db + "gyka.spouse_in_household.women.parent_in_household", "percent"),
        "d_eb_ee": deger_anahtar("d", db + "gyka.spouse_in_household.men.parent_in_household", "percent"),
        "d_ort_gk": deger_anahtar("d", db + "gyka.never_married.women.in_sibling_pairs", "percent"),
        "d_ort_ge": deger_anahtar("d", db + "gyka.never_married.men.in_sibling_pairs", "percent"),
        "d_ort_tk": deger_anahtar("d", db + "tsa.never_married.women.in_sibling_pairs", "percent"),
        "d_ort_te": deger_anahtar("d", db + "tsa.never_married.men.in_sibling_pairs", "percent"),
    }
    es.ekle("tum", "95%", "etiketler.json", "", "", "", "ortak.araliklar.ci_hane")
    es.ekle("a", "1–10", "etiketler.json", "", "", "", "figurler.figure3.altyazi.a")
    es.ekle("c", "0 or 5","etiketler.json", "", "", "", "figurler.figure3.c_satirlar.heaped")
    es.ekle("d", "18–34", "etiketler.json", "", "", "", "figurler.figure3.altyazi.d")

    def tam(t):
        return int(t.replace(",", ""))

    ic_ice = []
    for g in ["fruit", "meat"]:
        ic_ice += [(nb[(g, "all")], nb[(g, "not_deprived")]), (nb[(g, "all")], nb[(g, "deprived")])]
    for gr in GRUPLAR:
        ic_ice.append((nb[("fruit", gr)], nb[("meat", gr)]))
    ic_ice += [(nc[0], x) for x in nc[3:]] + [(nc[1], nc[2])]
    ic_ice += [(nc[0], nb[("fruit", "all")]), (nb[("fruit", "all")], nb[("meat", "all")])]
    for ek in ["g", "t"]:
        ic_ice += [(nd[f"n_d_k{ek}"], nd[f"h_d_k{ek}"]), (nd[f"n_d_h{ek}"], nd[f"n_d_e{ek}"]), (nd[f"n_d_h{ek}"], nd[f"n_d_k{ek}"]), (nd[f"n_d_e{ek}"], nd[f"n_d_k{ek}"])]
    d_tum = [v for v in nd.values()]
    for x in d_tum:
        for y in d_tum + nc + list(nb.values()):
            if x is not y and 1 <= abs(tam(x) - tam(y)) <= 19:
                raise AssertionError(f"altyazıda (d) sayısı ile başka bir sayının farkı 1–19: {x}, {y}")
    for buyuk, kucuk in ic_ice:
        if 1 <= abs(tam(buyuk) - tam(kucuk)) <= 19:
            raise AssertionError(f"altyazıda iç içe iki sayının farkı 1–19: {buyuk}, {kucuk}")

    metin = " ".join([
        fs.et(ay + "baslik"),
        fs.et(ay + "a").format(d1=d1, d10=d10),
        fs.et(ay + "b"),
        fs.et(ay + "c").format(**m5),
        fs.et(ay + "d").format(**dd),
        fs.et(ay + "renk"),
        fs.et(ay + "son").format(
            n_dekil=", ".join(dekil), n_vej=n_vej,
            n_b_tum=nb[("fruit", "all")], n_b_yd=nb[("fruit", "not_deprived")], n_b_y=nb[("fruit", "deprived")],
            n_b_et_tum=nb[("meat", "all")], n_b_et_yd=nb[("meat", "not_deprived")], n_b_et_y=nb[("meat", "deprived")],
            n_c=", ".join(nc), **nd),
    ])
    return f"**Figure {NO}.** " + metin, es.satirlar


def renk_olcumleri():
    r = fs.RENK
    ciftler = [
        ("(a) wives – husbands; (d) women – men", r["wife"], r["husband"]),
        ("(b) all couples – not deprived", r["difference"], r["deprivation"]["not_deprived"]),
        ("(b) all couples – deprived", r["difference"], r["deprivation"]["deprived"]),
        ("(b) not deprived – deprived", r["deprivation"]["not_deprived"], r["deprivation"]["deprived"]),
        ("(c) GYKA 2025 – TYPA 2023", r["survey"]["gyka"], r["survey"]["typa"]),
    ]
    satirlar = [f"# {AD}: panellerde yan yana gelen renkler", "", "ΔE*ab (CIE76), Machado 2009 benzetimi %100; gri ayrım CIE L* farkı.", "",
                "| Çift | Normal | Deuteranopi | Protanopi | Tritanopi | L* farkı |", "|---|---|---|---|---|---|"]
    en_kucuk = 1e9
    for ad, h1, h2 in ciftler:
        v = fd.cift_de(h1, h2)
        en_kucuk = min(en_kucuk, min(v.values()))
        satirlar.append(f"| {ad} | " + " | ".join(f"{v[k]:.1f}" for k in fd.KOSULLAR) + f" | {abs(fd.lstar(h1) - fd.lstar(h2)):.1f} |")
    satirlar += ["", "| Rol | Renk | L* |", "|---|---|---|"]
    for ad, h in [("wives, women", r["wife"]), ("husbands, men", r["husband"]), ("all couples, GYKA 2025", r["difference"]), ("TYPA 2023", r["survey"]["typa"]), ("not deprived", r["deprivation"]["not_deprived"]), ("deprived", r["deprivation"]["deprived"])]:
        satirlar.append(f"| {ad} | {h} | {fd.lstar(h):.1f} |")
    satirlar += ["", f"En küçük ΔE*ab (dört koşul, {len(ciftler)} çift): {en_kucuk:.1f}"]
    (fs.DENETIM_KLASORU / f"{AD}_renk_olcumleri.md").write_text("\n".join(satirlar) + "\n", encoding="utf-8")
    return en_kucuk


def ciz():
    fs.stil_kur()
    a, b, c, d = veriler()
    n_tutarlilik = tutarlilik(a, b, c, d)
    with fs.font_uyari_kaydi() as kutu:
        fig = plt.figure(figsize=(GEN * fs.MM, YUK * fs.MM))

        def kutu_ekle(x0, y0, w, h):
            return fig.add_axes([x0 / GEN, y0 / YUK, w / GEN, h / YUK])

        a_y0, a_h = YUK - 48.5, 40.0
        sag_kenar = 177.5
        a_sol, a_ara = 14.0, 5.5
        a_gen = (sag_kenar - a_sol - 2 * a_ara) / 3
        eks_a = [kutu_ekle(a_sol + j * (a_gen + a_ara), a_y0, a_gen, a_h) for j in range(3)]
        bc_y0, bc_h = YUK - 120.0, 56.0
        axb = kutu_ekle(5.0, bc_y0, 70.0, bc_h)
        c_etiket_x = 83.0
        axc = kutu_ekle(130.0, bc_y0, sag_kenar - 130.0, bc_h)
        d_y0, d_h = 13.0, 30.0
        d_etiket_x = 5.0
        d_gen, d_ara = 63.0, 6.0
        eks_d = [kutu_ekle(sag_kenar - 2 * d_gen - d_ara, d_y0, d_gen, d_h), kutu_ekle(sag_kenar - d_gen, d_y0, d_gen, d_h)]
        for ax in [eks_a[-1], axc, eks_d[1]]:
            assert abs((ax.get_position().x1 * GEN) - sag_kenar) < 1e-6
        for ax in eks_a:
            fs.cerceve(ax, kilavuz_y=True)
        fs.cerceve(axb, kilavuz_y=False, kilavuz_x=True)
        fs.cerceve(axc, kilavuz_y=False, kilavuz_x=True)
        for ax in eks_d:
            fs.cerceve(ax, kilavuz_y=False, kilavuz_x=True)
        panel_a(eks_a, a)
        panel_b(fig, axb, b)
        panel_c(fig, axc, c, c_etiket_x)
        panel_d(fig, eks_d, d, d_etiket_x, YUK)
        for harf, x, y in [("a", 1.2, a_y0 + a_h + 2.2), ("b", 1.2, bc_y0 + bc_h + 2.2), ("c", c_etiket_x - 3.0, bc_y0 + bc_h + 2.2), ("d", 1.2, d_y0 + d_h + 5.2)]:
            fs.panel_etiketi(fig, x, y, harf, YUK)
        yollar = fs.kaydet(fig, AD)
    denetim = fs.figur_denetimi(fig, yollar, kutu)
    plt.close(fig)
    metin, esleme = altyazi(a, c)
    fs.ALTYAZI_KLASORU.mkdir(parents=True, exist_ok=True)
    (fs.ALTYAZI_KLASORU / f"{AD.lower()}.md").write_text(metin + "\n", encoding="utf-8")
    fs.DENETIM_KLASORU.mkdir(parents=True, exist_ok=True)
    denetim["renk_en_kucuk_de"] = renk_olcumleri()
    denetim["veri_tutarliligi"] = n_tutarlilik
    return {"ad": AD, "no": NO, "yollar": yollar, "denetim": denetim, "esleme": esleme, "altyazi": metin, "boyut_mm": (GEN, YUK)}
