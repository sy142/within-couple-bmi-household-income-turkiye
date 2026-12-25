import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.legend_handler import HandlerTuple
from matplotlib.ticker import MultipleLocator, FixedLocator, NullFormatter

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import figur_stili as fs

AD = "Figure2"
NO = 2
GEN = fs.GENISLIK_TAM_MM
YUK = 156.0
ANKETLER = ["gyka", "tsa", "typa"]
CSV_ANKET = {"gyka": fs.et("ortak.anketler.gyka"), "tsa": fs.et("ortak.anketler.tsa"), "typa": fs.et("ortak.anketler.typa_cift")}
B_UST_PAY = 0.35
B_LEJANT_PAYI = 0.2
KAYDIRMA_KODLARI = ["shift_0_40", "shift_0_75", "shift_1_00", "shift_1_50", "shift_2_00"]
GOSTERILEN_KAYDIRMA = ["shift_1_00", "shift_2_00"]
SAYILAR_KAYDIRMA = {"shift_0_00": "shift_000", "shift_0_40": "shift_040", "shift_0_75": "shift_075", "shift_1_00": "shift_100", "shift_1_50": "shift_150", "shift_2_00": "shift_200"}
BIRIM_EKI = " " + "kg/m²"
EGRI_ANKET = {"gyka": fs.CIZGI["egri"], "tsa": fs.CIZGI["egri"], "typa": fs.CIZGI["egri"] + 0.5}
BANT_ANKET = {"gyka": fs.BANT_SAYDAMLIK["anket"], "tsa": fs.BANT_SAYDAMLIK["anket"], "typa": fs.BANT_SAYDAMLIK["anket"] + 0.08}
C_ANKET_ARALIK = 0.33
C_KAYDIRMA_BASLA = 0.115
C_KAYDIRMA_ADIM = 0.0


def e(yol):
    return fs.et("figurler.figure2." + yol)


def kaydirma_etiketi(kod, birimli=True):
    t = fs.et("ortak.kaydirma." + kod)
    return t if birimli else t.replace(BIRIM_EKI, "")


def kaydirma_degeri(kod):
    return float(fs.et("ortak.kaydirma_deger." + kod))


def gosterilen_mi(degerler):
    hedef = [kaydirma_degeri(k) for k in GOSTERILEN_KAYDIRMA]
    return np.isclose(np.asarray(degerler, dtype=float)[:, None], hedef).any(axis=1)


def veriler():
    v = fs.VERI_KLASORU
    a = pd.read_csv(v / "A3_fig2a_spline_curves.csv")
    a2 = pd.read_csv(v / "J2_fig2a_crossover_gyka_by_shift.csv")
    b = pd.read_csv(v / "J2_fig2b_difference_curve_by_income_rank.csv")
    b2 = pd.read_csv(v / "J2_fig2b_crossover_by_shift.csv")
    c = pd.read_csv(v / "J1_fig2c_share_wife_among_discordant_by_quintile.csv")
    d = pd.read_csv(v / "A1_fig2d_slopes.csv")
    for kol in ["n_discordant", "n_wife_with_obesity", "n_husband_with_obesity"]:
        if not (c[kol] >= 20).all():
            raise AssertionError(f"Figure 2(c): {kol} içinde 20'den küçük hücre var")
    if not ((a.boot_B_valid == 2000).all() and (b.B == 2000).all() and (b2.B == 2000).all()):
        raise AssertionError("bootstrap tekrar sayısı 2000 değil")
    return a, a2, b, b2, c, d


def tutarlilik(a2, b2, c, d):
    s = fs.sayilar()
    n = 0
    for kod in ["shift_0_00"] + KAYDIRMA_KODLARI:
        dg = kaydirma_degeri(kod)
        for an in ANKETLER:
            k = s[f"J2.crossover.{an}.{SAYILAR_KAYDIRMA[kod]}"]
            sat = b2[(b2.survey == CSV_ANKET[an]) & np.isclose(b2.shift_kg_m2, dg)].iloc[0]
            if k["estimate"] is None:
                assert sat.status != "crossover" and pd.isna(sat.crossover_income_rank)
            else:
                assert abs(k["estimate"] - sat.crossover_income_rank) < 1e-9
            n += 1
        sat = a2[np.isclose(a2.shift_kg_m2, dg)].iloc[0]
        assert abs(s[f"J2.crossover.gyka.{SAYILAR_KAYDIRMA[kod]}"]["estimate"] - sat.crossover_income_rank) < 1e-9
        n += 1
    for an in ANKETLER:
        for q in range(1, 6):
            k = s[f"J1.share_wife.{an}.q{q}.shift_000"]
            sat = c[(c.survey == CSV_ANKET[an]) & (c.shift_kg_m2 == 0) & (c.income_quintile == q)].iloc[0]
            assert abs(k["estimate"] - sat.share_wife) < 1e-9 and abs(k["lower"] - sat.ci_lower_household_clustered) < 1e-9
            assert k["n"] == sat.n_discordant
            n += 1
    for orn, an in [("gyka", "A0.primary"), ("tsa", "A1.tsa"), ("typa", "A1.typa"), ("gyka50", "A1.gyka50")]:
        for sonuc in ["wife", "husband"]:
            k = s[f"{an}.{sonuc}"] if orn != "gyka" else s[f"A0.primary.{sonuc}"]
            sat = d[(d["sample"] == orn) & (d.outcome == sonuc)].iloc[0]
            assert abs(k["estimate"] - sat.slope_kg_m2) < 1e-9 and abs(k["lower"] - sat.ci_lower) < 1e-9
            n += 1
    return n


def serit_etiketi(ax, metin):
    ax.text(-0.025, 0.5, metin, transform=ax.transAxes, ha="right", va="center", fontsize=fs.PUNTO["not"], linespacing=1.05)


def panel_a(ax, axs, a, a2):
    r = fs.RENK
    for k in ["husband", "wife"]:
        g = a[a.outcome == k].sort_values("R")
        ax.fill_between(g.R, g.boot_lower, g.boot_upper, color=r[k], alpha=fs.BANT_SAYDAMLIK["es"], lw=0, zorder=2)
    for k in ["husband", "wife"]:
        g = a[a.outcome == k].sort_values("R")
        sec = np.isin(np.round(g.R.values, 2), np.round(np.arange(0.05, 1.0, 0.1), 2))
        ax.plot(g.R, g.estimate_kg_m2, color=r[k], lw=fs.CIZGI["egri"], ls=fs.CIZGI_TIPI[k], zorder=4)
        ax.plot(g.R[sec], g.estimate_kg_m2[sec], ls="none", marker=fs.ISARET[k], ms=fs.ISARET_BOYU["egri"], mfc=r[k], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=5)
    gw = a[a.outcome == "wife"].sort_values("R")
    gh = a[a.outcome == "husband"].sort_values("R")
    ax.text(0.03, gw.boot_upper.iloc[0] + 0.08, fs.et("ortak.es.wives"), color=r["ink"], fontsize=fs.PUNTO["seri_etiketi"], fontweight=fs.AGIRLIK["vurgu"], ha="left", va="bottom")
    ax.text(0.03, gh.boot_lower.iloc[0] - 0.08, fs.et("ortak.es.husbands"), color=r["ink"], fontsize=fs.PUNTO["seri_etiketi"], fontweight=fs.AGIRLIK["vurgu"], ha="left", va="top")
    ax.set_xlim(0, 1)
    ax.set_ylim(25.2, 28.6)
    ax.xaxis.set_major_locator(MultipleLocator(0.2))
    ax.xaxis.set_major_formatter(NullFormatter())
    ax.yaxis.set_major_locator(MultipleLocator(0.5))
    ax.yaxis.set_major_formatter(fs.eksen_bicimi(1))
    ax.set_ylabel(e("a_y"))

    vurgu = r["difference"]
    s0 = a2[a2.shift_kg_m2 == 0].iloc[0]
    y1, y0 = 1.0, 0.0
    axs.plot([s0.boot_lower, s0.boot_upper], [y1, y1], color=vurgu, lw=fs.CIZGI["aralik_kalin"], solid_capstyle="butt", zorder=3)
    for u in [s0.boot_lower, s0.boot_upper]:
        axs.plot([u, u], [y1 - 0.22, y1 + 0.22], color=vurgu, lw=1.0, zorder=3)
    axs.plot([s0.crossover_income_rank], [y1], marker=fs.ISARET["difference"], ms=fs.ISARET_BOYU["ana"], mfc=vurgu, mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
    kay = a2[gosterilen_mi(a2.shift_kg_m2)].sort_values("shift_kg_m2")
    assert len(kay) == len(GOSTERILEN_KAYDIRMA)
    axs.plot(kay.crossover_income_rank, np.repeat(y0, len(kay)), ls="none", marker=fs.ISARET["difference"], ms=fs.ISARET_BOYU["kucuk"], mfc="white", mec=vurgu, mew=fs.CIZGI["bos_isaret_kenar"], zorder=4)
    alt = kaydirma_etiketi(GOSTERILEN_KAYDIRMA[0], False)
    ust = kaydirma_etiketi(GOSTERILEN_KAYDIRMA[-1], False)
    axs.text(0.015, y1, e("a_serit_satirlar.sabitsiz"), ha="left", va="center", fontsize=fs.PUNTO["not"])
    axs.text(0.015, y0 - 0.05, e("a_serit_satirlar.kaydirma").format(alt=alt, ust=ust), ha="left", va="center", fontsize=fs.PUNTO["not"], linespacing=1.0)
    axs.set_xlim(0, 1)
    axs.set_ylim(-0.75, 1.6)
    axs.set_yticks([])
    axs.xaxis.set_major_locator(MultipleLocator(0.2))
    axs.xaxis.set_major_formatter(fs.eksen_bicimi(1))
    axs.set_xlabel(e("x_gelir"))
    serit_etiketi(axs, e("serit_y"))


def panel_b(ax, axs, b, b2):
    r = fs.RENK
    ton = r["survey"]
    veri_ust = float(b.pointwise_boot_upper.max())
    veri_alt = min(float(b.pointwise_boot_lower.min()), -max(kaydirma_degeri(k) for k in GOSTERILEN_KAYDIRMA))
    y_ust = veri_ust + B_UST_PAY
    y_alt = (veri_alt - 0.15 - B_LEJANT_PAYI * y_ust) / (1 - B_LEJANT_PAYI)
    ax.set_xlim(0, 1)
    ax.set_ylim(y_alt, y_ust)
    ax.axhline(0, color=r["zero"], lw=fs.CIZGI["sifir"], zorder=3)
    for kod in GOSTERILEN_KAYDIRMA:
        dg = kaydirma_degeri(kod)
        ax.plot([0.0, 1.0], [-dg, -dg], color=r["zero"], lw=fs.CIZGI["kaydirma"], ls=fs.CIZGI_TIPI["sabit_ekleme"], alpha=0.8, zorder=2, solid_capstyle="butt")
        ax.text(1.012, -dg, kaydirma_etiketi(kod, False), transform=ax.get_yaxis_transform(), fontsize=fs.PUNTO["not"], ha="left", va="center", color=r["ink"], clip_on=False)
    for an in ANKETLER[::-1]:
        g = b[b.survey == CSV_ANKET[an]].sort_values("income_rank")
        ax.fill_between(g.income_rank, g.pointwise_boot_lower, g.pointwise_boot_upper, color=ton[an], alpha=BANT_ANKET[an], lw=0, zorder=1)
    for an in ANKETLER[::-1]:
        g = b[b.survey == CSV_ANKET[an]].sort_values("income_rank")
        ax.plot(g.income_rank, g.fitted_difference_wife_minus_husband_kg_m2, color=ton[an], lw=EGRI_ANKET[an], ls=fs.CIZGI_TIPI[an], zorder=4)
    for an in ANKETLER:
        k = b2[b2.survey == CSV_ANKET[an]]
        s0 = k[k.shift_kg_m2 == 0].iloc[0]
        ax.plot([s0.crossover_income_rank], [0], marker=fs.ISARET[an], ms=fs.ISARET_BOYU["ana"], mfc=ton[an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=7)
        for _, s in k[gosterilen_mi(k.shift_kg_m2) & (k.status == "crossover")].iterrows():
            ax.plot([s.crossover_income_rank], [-s.shift_kg_m2], marker=fs.ISARET[an], ms=fs.ISARET_BOYU["kucuk"], mfc="white", mec=ton[an], mew=fs.CIZGI["bos_isaret_kenar"], zorder=6)
    h1 = [Line2D([], [], color=ton[an], lw=EGRI_ANKET[an], ls=fs.CIZGI_TIPI[an], marker=fs.ISARET[an], ms=4.4, mfc=ton[an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for an in ANKETLER]
    l1 = [e(f"b_lejant_anketler.{an}") for an in ANKETLER]
    lej1 = ax.legend(h1, l1, loc="lower left", ncol=1, handlelength=2.2, borderaxespad=0.3, handletextpad=0.5, labelspacing=0.25)
    lej1.set_zorder(9)
    ax.xaxis.set_major_locator(MultipleLocator(0.2))
    ax.xaxis.set_major_formatter(NullFormatter())
    ax.yaxis.set_major_locator(MultipleLocator(1))
    ax.yaxis.set_major_formatter(fs.eksen_bicimi(0))
    ax.set_ylabel(e("b_y"))

    satir = {"gyka": 2, "tsa": 1, "typa": 0}
    for an in ANKETLER:
        k = b2[b2.survey == CSV_ANKET[an]]
        s0 = k[k.shift_kg_m2 == 0].iloc[0]
        y = satir[an]
        axs.plot([s0.boot_lower, s0.boot_upper], [y, y], color=ton[an], lw=fs.CIZGI["aralik_kalin"], solid_capstyle="butt", zorder=3)
        for u in [s0.boot_lower, s0.boot_upper]:
            axs.plot([u, u], [y - 0.28, y + 0.28], color=ton[an], lw=1.0, zorder=3)
        axs.plot([s0.crossover_income_rank], [y], marker=fs.ISARET[an], ms=fs.ISARET_BOYU["ana"] - 0.4, mfc=ton[an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
        axs.text(0.015, y, e(f"b_serit_satirlar.{an}"), ha="left", va="center", fontsize=fs.PUNTO["not"])
    axs.set_xlim(0, 1)
    axs.set_ylim(-0.6, 2.6)
    axs.set_yticks([])
    axs.xaxis.set_major_locator(MultipleLocator(0.2))
    axs.xaxis.set_major_formatter(fs.eksen_bicimi(1))
    axs.set_xlabel(e("x_gelir"))
    serit_etiketi(axs, e("serit_y"))


def panel_c(ax, c):
    r = fs.RENK
    ton = r["survey"]
    kay = dict(zip(ANKETLER, [-C_ANKET_ARALIK, 0.0, C_ANKET_ARALIK]))
    ref = float(e("c_referans_yuzde"))
    ax.axhline(ref, color=r["zero"], lw=fs.CIZGI["sifir"], zorder=2)
    ax.text(0.53, ref + 0.8, fs.sayi(ref, 0) + "%", fontsize=fs.PUNTO["not"], ha="left", va="bottom", color=r["ink"])
    for an in ANKETLER:
        g = c[c.survey == CSV_ANKET[an]]
        g0 = g[g.shift_kg_m2 == 0].sort_values("income_quintile")
        x = g0.income_quintile.values + kay[an]
        for q in g0.income_quintile.values:
            gs = g[(g.income_quintile == q) & gosterilen_mi(g.shift_kg_m2)].sort_values("shift_kg_m2")
            assert len(gs) == len(GOSTERILEN_KAYDIRMA)
            assert np.all(np.diff(gs.share_wife.values) > 0)
            xs = q + kay[an] + C_KAYDIRMA_BASLA + C_KAYDIRMA_ADIM * np.arange(len(gs))
            ax.plot(xs, 100 * gs.share_wife.values, ls="none", marker=fs.ISARET[an], ms=fs.ISARET_BOYU["en_kucuk"], mfc="white", mec=ton[an], mew=0.85, zorder=3)
        ax.vlines(x, 100 * g0.ci_lower_household_clustered, 100 * g0.ci_upper_household_clustered, color=ton[an], lw=fs.CIZGI["aralik"], zorder=4)
        ax.plot(x, 100 * g0.share_wife, ls="none", marker=fs.ISARET[an], ms=fs.ISARET_BOYU["ana"], mfc=ton[an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=5)
    h = [Line2D([], [], color=ton[an], lw=fs.CIZGI["aralik"], marker=fs.ISARET[an], ms=fs.ISARET_BOYU["ana"], mfc=ton[an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for an in ANKETLER]
    for hh in h:
        hh.set_linestyle("none")
    l = [e(f"c_lejant_anketler.{an}") for an in ANKETLER]
    alt = kaydirma_etiketi(GOSTERILEN_KAYDIRMA[0], False)
    ust = kaydirma_etiketi(GOSTERILEN_KAYDIRMA[-1], False)
    kucukler = tuple(Line2D([], [], ls="none", marker=fs.ISARET[an], ms=fs.ISARET_BOYU["en_kucuk"], mfc="white", mec=ton[an], mew=0.85) for an in ANKETLER)
    h.append(kucukler)
    l.append(e("c_lejant_kaydirma").format(alt=alt, ust=ust))
    ax.legend(h, l, loc="lower left", borderaxespad=0.35, labelspacing=0.32, handlelength=2.0, handler_map={tuple: HandlerTuple(ndivide=None, pad=0.1)})
    ax.set_xlim(0.48, 5.66)
    ax.set_ylim(22, 90)
    ax.xaxis.set_major_locator(FixedLocator([1, 2, 3, 4, 5]))
    ax.set_xticklabels([fs.et(f"ortak.gelir.beslik_kisa.q{q}") for q in range(1, 6)])
    ax.tick_params(axis="x", pad=3.2)
    fs.gelir_cipleri(ax, fs.gelir_rampasi(5))
    for q in range(1, 6):
        tam = fs.et(f"ortak.gelir.beslik.q{q}")
        alt_s, ust_s = re.search(r"\((.*)\)", tam).group(1).split(fs.EN_DASH)
        kisa = e(f"c_beslik_araliklari.{q}")
        k_alt, k_ust = kisa.split(fs.EN_DASH)
        assert np.isclose(float(alt_s), float(k_alt)) and np.isclose(float(ust_s), float(k_ust))
        ax.annotate(kisa, xy=(q, 0), xycoords=("data", "axes fraction"), xytext=(0, -15.5), textcoords="offset points", ha="center", va="top", fontsize=fs.PUNTO["tik"], color=r["ink"])
    ax.yaxis.set_major_locator(MultipleLocator(10))
    ax.yaxis.set_major_formatter(fs.eksen_bicimi(0))
    ax.set_xlabel(e("c_x"), labelpad=12.5)
    ax.set_ylabel(e("c_y"))


def panel_d(ax, d):
    r = fs.RENK
    orneklem = ["gyka", "tsa", "typa", "gyka50"]
    anket_rengi = {"gyka": r["survey"]["gyka"], "tsa": r["survey"]["tsa"], "typa": r["survey"]["typa"], "gyka50": r["survey"]["gyka"]}
    seri = [("wife", 0.24), ("husband", 0.0), ("difference", -0.24)]
    ax.axvline(0, color=r["zero"], lw=fs.CIZGI["sifir"], zorder=2)
    for i, o in enumerate(orneklem):
        y = len(orneklem) - 1 - i
        if i % 2 == 0:
            ax.axhspan(y - 0.5, y + 0.5, color=r["grid"], alpha=0.5, lw=0, zorder=0)
        for k, dy in seri:
            renk = anket_rengi[o] if k == "difference" else r[k]
            isaret = fs.ISARET[o] if k == "difference" else fs.ISARET[k]
            s = d[(d["sample"] == o) & (d.outcome == k)].iloc[0]
            ax.plot([s.ci_lower, s.ci_upper], [y + dy, y + dy], color=renk, lw=fs.CIZGI["aralik"] + 0.1, solid_capstyle="butt", zorder=3)
            ax.plot([s.slope_kg_m2], [y + dy], ls="none", marker=isaret, ms=fs.ISARET_BOYU["ana"] - 0.2, mfc=renk, mec=r["ink"], mew=fs.CIZGI["isaret_kenar"], zorder=4)
    h = [Line2D([], [], color=r[k], lw=fs.CIZGI["aralik"] + 0.1, marker=fs.ISARET[k], ms=fs.ISARET_BOYU["ana"] - 0.6, mfc=r[k], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for k in ["wife", "husband"]]
    h.append(tuple(Line2D([], [], ls="none", marker=fs.ISARET[an], ms=fs.ISARET_BOYU["kucuk"], mfc=r["survey"][an], mec=r["ink"], mew=fs.CIZGI["isaret_kenar"]) for an in ANKETLER))
    l = [e(f"d_seriler.{k}") for k in ["wife", "husband", "difference"]]
    lej = ax.legend(h, l, loc="lower left", bbox_to_anchor=(0.0, 1.0), ncol=3, frameon=False, borderaxespad=0.25, borderpad=0.0,
                    handlelength=2.0, handletextpad=0.45, columnspacing=1.0, handler_map={tuple: HandlerTuple(ndivide=None, pad=0.15)})
    lej.set_in_layout(False)
    ax.set_yticks(range(len(orneklem)))
    ax.set_yticklabels([e(f"d_satirlar.{o}") for o in orneklem[::-1]])
    ax.set_ylim(-0.6, len(orneklem) - 0.4)
    ax.set_xlim(-3.6, 2.6)
    ax.xaxis.set_major_locator(MultipleLocator(1))
    ax.xaxis.set_major_formatter(fs.eksen_bicimi(0))
    ax.tick_params(axis="y", length=0)
    ax.set_xlabel(e("d_x"))


class Esleme:
    def __init__(self):
        self.satirlar = []

    def ekle(self, parca, metin, tur, anahtar="", alan="", yuvarlak="", etiket=""):
        self.satirlar.append({"figure": AD, "part": parca, "text": metin, "source_type": tur, "sayilar_key": anahtar, "field": alan, "sayilar_rounded": yuvarlak, "label_path": etiket})
        return metin


def altyazi(b2):
    s = fs.sayilar()
    es = Esleme()
    ay = "figurler.figure2.altyazi."

    def sayi_anahtar(parca, anahtar, alan="value", nd=0):
        k = s[anahtar]
        metin = fs.sayi(k[alan], nd)
        yuv = k.get("rounded", "") if alan == "value" else ""
        if alan == "value" and yuv and yuv != metin:
            raise AssertionError(f"{anahtar}: {metin} ile sayilar.json {yuv} farklı")
        return es.ekle(parca, metin, "sayilar.json", anahtar, alan, yuv)

    g0 = s["J2.crossover.gyka.shift_000"]
    donus = fs.sayi(g0["estimate"], 3)
    donus_ar = fs.aralik(g0["lower"], g0["upper"], 3)
    assert donus == g0["rounded_estimate"] and donus_ar == g0["rounded_interval"]
    es.ekle("a", donus, "sayilar.json", "J2.crossover.gyka.shift_000", "estimate", g0["rounded_estimate"])
    es.ekle("a", donus_ar, "sayilar.json", "J2.crossover.gyka.shift_000", "lower;upper", g0["rounded_interval"])
    ks = s["A3.curve_intersection.gyka.shift_000"]
    kesisim = fs.sayi(ks["estimate"], 3)
    kesisim_ar = fs.aralik(ks["lower"], ks["upper"], 3)
    assert ks["status"] == "crossover" and kesisim == ks["rounded_estimate"] and kesisim_ar == ks["rounded_interval"]
    assert ks["interval_type"] == g0["interval_type"]
    es.ekle("a", kesisim, "sayilar.json", "A3.curve_intersection.gyka.shift_000", "estimate", ks["rounded_estimate"])
    es.ekle("a", kesisim_ar, "sayilar.json", "A3.curve_intersection.gyka.shift_000", "lower;upper", ks["rounded_interval"])
    q51 = {}
    for tur in ["observed", "expected"]:
        anahtar = f"J1.share_wife_independent.gyka.q5_minus_q1_{tur}.shift_000"
        k = s[anahtar]
        assert k["unit"] == "percentage points"
        metin_q = fs.sayi(k["value"], 1)
        if metin_q != k["rounded"]:
            raise AssertionError(f"{anahtar}: {metin_q} ile sayilar.json {k['rounded']} farklı")
        q51[tur] = es.ekle("c", metin_q, "sayilar.json", anahtar, "value", k["rounded"])
    gozlenen_fark = 100 * (s["J1.share_wife.gyka.q5.shift_000"]["estimate"] - s["J1.share_wife.gyka.q1.shift_000"]["estimate"])
    assert abs(gozlenen_fark - s["J1.share_wife_independent.gyka.q5_minus_q1_observed.shift_000"]["value"]) < 1e-6
    etiketler = [kaydirma_etiketi(k) for k in GOSTERILEN_KAYDIRMA]
    liste = ", ".join(t.replace(BIRIM_EKI, "") for t in etiketler[:-1]) + " or " + etiketler[-1]
    for k in GOSTERILEN_KAYDIRMA:
        es.ekle("a", kaydirma_etiketi(k), "etiketler.json", f"J2.crossover.gyka.{SAYILAR_KAYDIRMA[k]}", "scenario", "", f"ortak.kaydirma.{k}")
    tum_etiket = [kaydirma_etiketi(k) for k in KAYDIRMA_KODLARI]
    tum_liste = ", ".join(t.replace(BIRIM_EKI, "") for t in tum_etiket[:-1]) + ", and " + tum_etiket[-1]
    for k in KAYDIRMA_KODLARI:
        es.ekle("senaryolar", kaydirma_etiketi(k), "etiketler.json", "", "", "", f"ortak.kaydirma.{k}")

    def ilk_donussuz(an):
        bulunan = None
        for k in ["shift_0_00"] + KAYDIRMA_KODLARI:
            durum = s[f"J2.crossover.{an}.{SAYILAR_KAYDIRMA[k]}"]["status"]
            if durum != "crossover" and bulunan is None:
                bulunan = k
            if bulunan is not None and durum == "crossover":
                raise AssertionError(f"{an}: dönüşsüz senaryodan sonra yine dönüş var")
        return bulunan

    k_typa = ilk_donussuz("typa")
    k_g50 = ilk_donussuz("gyka50")
    typa_yok = es.ekle("b", kaydirma_etiketi(k_typa), "sayilar.json", f"J2.crossover.typa.{SAYILAR_KAYDIRMA[k_typa]}", "status", s[f"J2.crossover.typa.{SAYILAR_KAYDIRMA[k_typa]}"]["status"], f"ortak.kaydirma.{k_typa}")
    gyka50_yok = es.ekle("b", kaydirma_etiketi(k_g50), "sayilar.json", f"J2.crossover.gyka50.{SAYILAR_KAYDIRMA[k_g50]}", "status", s[f"J2.crossover.gyka50.{SAYILAR_KAYDIRMA[k_g50]}"]["status"], f"ortak.kaydirma.{k_g50}")
    b2_yok = b2[b2.status != "crossover"]
    assert np.isclose(b2_yok[b2_yok.survey == CSV_ANKET["typa"]].shift_kg_m2.min(), kaydirma_degeri(k_typa))

    es.ekle("c", "30 kg/m²", "etiketler.json", "", "", "", "ortak.terimler.obezite")
    kalt = es.ekle("c", kaydirma_etiketi(GOSTERILEN_KAYDIRMA[0], False), "etiketler.json", "", "", "", f"ortak.kaydirma.{GOSTERILEN_KAYDIRMA[0]}")
    kust = es.ekle("c", kaydirma_etiketi(GOSTERILEN_KAYDIRMA[-1]), "etiketler.json", "", "", "", f"ortak.kaydirma.{GOSTERILEN_KAYDIRMA[-1]}")
    uq = {}
    for an in ANKETLER:
        parcalar = []
        for q in range(1, 6):
            anahtar = f"J1.share_wife.{an}.q{q}.shift_000"
            parcalar.append(es.ekle("c", fs.sayi(s[anahtar]["n"], 0), "sayilar.json", anahtar, "n", ""))
        uq[an] = ", ".join(parcalar)

    B = s["J2.crossover.gyka.shift_000"]["B"]
    assert B == s["A0.bootstrap_B"]["value"] == 2000
    Bm = es.ekle("son", fs.sayi(B, 0), "sayilar.json", "J2.crossover.gyka.shift_000", "B", "")
    es.ekle("son", fs.sayi(B, 0), "sayilar.json", "A0.bootstrap_B", "value", s["A0.bootstrap_B"]["rounded"])
    n = {
        "n_gyka": sayi_anahtar("son", "A0.primary.n_couples"),
        "h_gyka": sayi_anahtar("son", "A0.primary.n_households"),
        "n_tsa": sayi_anahtar("son", "A1.tsa.n_couples"),
        "h_tsa": sayi_anahtar("son", "A1.tsa.n_households"),
        "n_typa": sayi_anahtar("son", "A1.typa.n_couples"),
        "h_typa": sayi_anahtar("son", "A1.typa.n_households"),
        "n_gyka50": sayi_anahtar("son", "A1.gyka50.n_couples"),
        "h_gyka50": sayi_anahtar("son", "A1.gyka50.n_households"),
        "u_gyka": sayi_anahtar("son", "J1.n_discordant.gyka.shift_000"),
        "u_tsa": sayi_anahtar("son", "J1.n_discordant.tsa.shift_000"),
        "u_typa": sayi_anahtar("son", "J1.n_discordant.typa.shift_000"),
    }
    for an in ANKETLER:
        toplam = sum(s[f"J1.share_wife.{an}.q{q}.shift_000"]["n"] for q in range(1, 6))
        assert toplam == s[f"J1.n_discordant.{an}.shift_000"]["value"]
    for parca in ["95%"]:
        es.ekle("tum", parca, "etiketler.json", "", "", "", "ortak.araliklar.ci_hane; ortak.araliklar.bootstrap")
    es.ekle("son", "50+", "etiketler.json", "", "", "", "ortak.terimler.iki_es_50")

    metin = " ".join([
        fs.et(ay + "baslik"),
        fs.et(ay + "a").format(gyka_donus=donus, gyka_donus_aralik=donus_ar, kaydirma_liste=liste, kesisim=kesisim, kesisim_aralik=kesisim_ar),
        fs.et(ay + "b").format(typa_yok=typa_yok, gyka50_yok=gyka50_yok, kaydirma_liste=liste),
        fs.et(ay + "c").format(kaydirma_alt=kalt, kaydirma_ust=kust, u_q_gyka=uq["gyka"], u_q_tsa=uq["tsa"], u_q_typa=uq["typa"], q51_gozlenen=q51["observed"], q51_beklenen=q51["expected"]),
        fs.atif_coz(fs.et(ay + "senaryolar")).format(tum_kaydirma=tum_liste),
        fs.et(ay + "d"),
        fs.et(ay + "renk"),
        fs.et(ay + "son").format(B=Bm, **n),
    ])
    es.ekle("c", "1–5", "etiketler.json", "", "", "", "ortak.gelir.beslik_kisa")
    def tam(t):
        return int(t.replace(",", ""))

    ic_ice = [("n_gyka", "h_gyka"), ("n_tsa", "h_tsa"), ("n_typa", "h_typa"), ("n_gyka50", "h_gyka50"), ("n_gyka", "n_gyka50")]
    for buyuk, kucuk in ic_ice:
        if 1 <= tam(n[buyuk]) - tam(n[kucuk]) <= 19:
            raise AssertionError(f"altyazıda iç içe iki sayının farkı 1–19: {buyuk}, {kucuk}")
    for an in ANKETLER:
        for q in range(1, 6):
            if 1 <= tam(n[f"u_{an}"]) - s[f"J1.share_wife.{an}.q{q}.shift_000"]["n"] <= 19:
                raise AssertionError(f"altyazıda toplam ile dilim farkı 1–19: {an} q{q}")
    return f"**Figure {NO}.** " + metin, es.satirlar


def ciz():
    fs.stil_kur()
    a, a2, b, b2, c, d = veriler()
    n_tutarlilik = tutarlilik(a2, b2, c, d)
    with fs.font_uyari_kaydi() as kutu:
        fig = plt.figure(figsize=(GEN * fs.MM, YUK * fs.MM))

        def kutu_ekle(x0, y0, w, h):
            return fig.add_axes([x0 / GEN, y0 / YUK, w / GEN, h / YUK])

        sol, sag, gen = 16.0, 113.0, 64.5
        gen_sag = 58.5
        alt, yuk_alt = 17.0, 56.0
        serit_y0, serit_h = 91.0, 10.5
        ana_y0, ana_h = serit_y0 + serit_h + 1.4, 45.5
        axa = kutu_ekle(sol, ana_y0, gen, ana_h)
        axa_s = kutu_ekle(sol, serit_y0, gen, serit_h)
        axb = kutu_ekle(sag, ana_y0, gen_sag, ana_h)
        axb_s = kutu_ekle(sag, serit_y0, gen_sag, serit_h)
        axc = kutu_ekle(sol, alt, gen, yuk_alt)
        axd = kutu_ekle(sag, alt, gen_sag, yuk_alt)
        for ax in [axa, axb, axc]:
            fs.cerceve(ax, kilavuz_y=True)
        for ax in [axa_s, axb_s]:
            fs.cerceve(ax, kilavuz_y=False)
        fs.cerceve(axd, kilavuz_y=False, kilavuz_x=True)
        panel_a(axa, axa_s, a, a2)
        panel_b(axb, axb_s, b, b2)
        panel_c(axc, c)
        panel_d(axd, d)
        ust_y = ana_y0 + ana_h + 2.2
        orta_y = alt + yuk_alt + 2.2
        for harf, x, y in [("a", 1.2, ust_y), ("b", 86.0, ust_y), ("c", 1.2, orta_y), ("d", 86.0, orta_y)]:
            fs.panel_etiketi(fig, x, y, harf, YUK)
        yollar = fs.kaydet(fig, AD)
    denetim = fs.figur_denetimi(fig, yollar, kutu)
    plt.close(fig)
    metin, esleme = altyazi(b2)
    fs.ALTYAZI_KLASORU.mkdir(parents=True, exist_ok=True)
    (fs.ALTYAZI_KLASORU / f"{AD.lower()}.md").write_text(metin + "\n", encoding="utf-8")
    denetim["veri_tutarliligi"] = n_tutarlilik
    return {"ad": AD, "no": NO, "yollar": yollar, "denetim": denetim, "esleme": esleme, "altyazi": metin, "boyut_mm": (GEN, YUK)}
