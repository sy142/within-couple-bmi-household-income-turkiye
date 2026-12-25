import itertools
import json
import sys
from pathlib import Path

import numpy as np
from PIL import Image
from colorspacious import cspace_convert

sys.path.insert(0, str(Path(__file__).resolve().parent))
import figur_stili as fs

import matplotlib.pyplot as plt

KOSULLAR = {
    "normal": None,
    "deuteranopia": {"name": "sRGB1+CVD", "cvd_type": "deuteranomaly", "severity": 100},
    "protanopia": {"name": "sRGB1+CVD", "cvd_type": "protanomaly", "severity": 100},
    "tritanopia": {"name": "sRGB1+CVD", "cvd_type": "tritanomaly", "severity": 100},
}
BASLIK = {
    "normal": "Özgün",
    "deuteranopia": "Deuteranopi (%100)",
    "protanopia": "Protanopi (%100)",
    "tritanopia": "Tritanopi (%100)",
    "gri": "Gri tonlama (CIE L*)",
}


def rgb(h):
    h = h.lstrip("#")
    return np.array([int(h[i:i + 2], 16) / 255 for i in (0, 2, 4)])


def sim(x, kosul):
    if KOSULLAR[kosul] is None:
        return x
    return np.clip(cspace_convert(x, KOSULLAR[kosul], "sRGB1"), 0, 1)


def lab(x):
    return cspace_convert(x, "sRGB1", "CIELab")


def de76(a, b):
    return float(np.linalg.norm(lab(a) - lab(b)))


def lstar(h):
    return float(lab(rgb(h))[0])


def kontrast_beyaz(h):
    c = rgb(h)
    c = np.where(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055) ** 2.4)
    y = 0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2]
    return 1.05 / (y + 0.05)


def cift_de(h1, h2):
    return {k: de76(sim(rgb(h1), k), sim(rgb(h2), k)) for k in KOSULLAR}


def rol_renkleri():
    r = fs.RENK
    roller = [
        ("wives", r["wife"]),
        ("husbands", r["husband"]),
        ("difference / GYKA 2025", r["survey"]["gyka"]),
        ("TSA 2022", r["survey"]["tsa"]),
        ("TYPA 2023", r["survey"]["typa"]),
    ]
    roller += [(f"income {i + 1}", h) for i, h in enumerate(r["income"])]
    roller += [("not deprived", r["deprivation"]["not_deprived"]), ("deprived", r["deprivation"]["deprived"])]
    return roller


def palet_olcumleri():
    r = fs.RENK
    s = r["survey"]
    d = r["deprivation"]
    ciftler = {
        "wife_husband": (r["wife"], r["husband"]),
        "gyka_tsa": (s["gyka"], s["tsa"]),
        "tsa_typa": (s["tsa"], s["typa"]),
        "gyka_typa": (s["gyka"], s["typa"]),
        "difference_wife": (r["difference"], r["wife"]),
        "difference_husband": (r["difference"], r["husband"]),
        "deprivation_pair": (d["not_deprived"], d["deprived"]),
    }
    olcum = {"pairs": {}, "groups": {}, "L_star": {}, "contrast_white": {}}
    for ad, (a, b) in ciftler.items():
        olcum["pairs"][ad] = cift_de(a, b)
    gruplar = {
        "survey_tones_vs_spouses_min": list(itertools.product(s.values(), [r["wife"], r["husband"]])),
        "income_adjacent_min": list(zip(r["income"][:-1], r["income"][1:])),
        "deprivation_vs_spouses_min": list(itertools.product(d.values(), [r["wife"], r["husband"]])),
        "deprivation_vs_accent_family_min": list(itertools.product(d.values(), s.values())),
        "deprivation_vs_income_min": list(itertools.product(d.values(), r["income"])),
    }
    for ad, liste in gruplar.items():
        olcum["groups"][ad] = {k: min(de76(sim(rgb(a), k), sim(rgb(b), k)) for a, b in liste) for k in KOSULLAR}
    for ad, h in rol_renkleri():
        olcum["L_star"][ad] = lstar(h)
        olcum["contrast_white"][ad] = kontrast_beyaz(h)
    return olcum


def palet_raporu_yaz():
    fs.DENETIM_KLASORU.mkdir(parents=True, exist_ok=True)
    o = palet_olcumleri()
    satirlar = ["Rol renkleri, CIELAB ΔE*ab (CIE76), Machado 2009 benzetimi (şiddet %100); gri ayrım CIE L* farkıdır.", ""]
    satirlar.append("| Çift ya da grup | Normal | Deuteranopi | Protanopi | Tritanopi |")
    satirlar.append("|---|---|---|---|---|")
    for ad, v in list(o["pairs"].items()) + list(o["groups"].items()):
        satirlar.append(f"| {ad} | " + " | ".join(f"{v[k]:.1f}" for k in KOSULLAR) + " |")
    satirlar.append("")
    satirlar.append("| Rol | Renk | L* | Beyaza kontrast |")
    satirlar.append("|---|---|---|---|")
    for ad, h in rol_renkleri():
        satirlar.append(f"| {ad} | {h} | {o['L_star'][ad]:.1f} | {o['contrast_white'][ad]:.2f} |")
    lw, lh = o["L_star"]["wives"], o["L_star"]["husbands"]
    satirlar.append("")
    satirlar.append(f"Kadın–koca L* farkı: {abs(lw - lh):.1f}")
    ls = [o["L_star"][k] for k in ("difference / GYKA 2025", "TSA 2022", "TYPA 2023")]
    satirlar.append(f"Anket tonlarının L* farkları: GYKA–TSA {abs(ls[0] - ls[1]):.1f}, TSA–TYPA {abs(ls[1] - ls[2]):.1f}")
    (fs.DENETIM_KLASORU / "palet_olcumleri.md").write_text("\n".join(satirlar) + "\n", encoding="utf-8")
    (fs.DENETIM_KLASORU / "palet_olcumleri.json").write_text(json.dumps(o, ensure_ascii=False, indent=1), encoding="utf-8")
    return o


def goruntu_sim(x, kosul):
    if kosul == "gri":
        L = cspace_convert(x, "sRGB1", "CIELab")[..., 0] / 100
        return np.clip(np.repeat(L[..., None], 3, axis=2), 0, 1)
    if KOSULLAR[kosul] is None:
        return x
    return np.clip(cspace_convert(x, KOSULLAR[kosul], "sRGB1"), 0, 1)


def gri_renk(h):
    L = lab(rgb(h))[0] / 100
    return np.array([L, L, L])


def renk_panosu(png, ad):
    fs.DENETIM_KLASORU.mkdir(parents=True, exist_ok=True)
    with Image.open(png) as im:
        im = im.convert("RGB")
        im = im.resize((1600, int(1600 * im.height / im.width)), Image.LANCZOS)
        x = np.asarray(im).astype(float) / 255
    plt.rcParams.update({"font.family": [fs.FONT_AILESI], "font.size": 9})
    fig, eks = plt.subplots(2, 3, figsize=(16, 10.4))
    kosullar = ["normal", "deuteranopia", "protanopia", "tritanopia", "gri"]
    for ax, k in zip(eks.flat, kosullar):
        ax.imshow(goruntu_sim(x, k))
        ax.set_title(BASLIK[k], fontsize=11)
        ax.set_xticks([])
        ax.set_yticks([])
    ax = eks.flat[5]
    roller = rol_renkleri()
    for j, k in enumerate(kosullar):
        for i, (rad, h) in enumerate(roller):
            renk = gri_renk(h) if k == "gri" else sim(rgb(h), k)
            ax.add_patch(plt.Rectangle((j, -i - 1), 0.92, 0.85, color=renk))
    for i, (rad, h) in enumerate(roller):
        ax.text(-0.08, -i - 0.57, f"{rad} {h}", ha="right", va="center", fontsize=8.5)
    for j, k in enumerate(["Özgün", "Deut.", "Prot.", "Trit.", "Gri"]):
        ax.text(j + 0.46, 0.15, k, ha="center", va="bottom", fontsize=8.5)
    ax.set_xlim(-3.2, 5)
    ax.set_ylim(-len(roller) - 0.3, 0.9)
    ax.axis("off")
    ax.set_title("Rol renkleri", fontsize=11)
    fig.tight_layout()
    yol = fs.DENETIM_KLASORU / f"{ad}_renk_denetimi.png"
    fig.savefig(yol, dpi=200, metadata={"Software": None})
    plt.close(fig)
    fs.stil_kur()
    return yol
