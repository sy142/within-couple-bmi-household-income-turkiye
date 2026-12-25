import csv
import io
import json
import logging
import re
import subprocess
import warnings
from contextlib import contextmanager
from pathlib import Path

import numpy as np
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.text import Text
from matplotlib.ticker import FuncFormatter
from PIL import Image

KOK = Path(__file__).resolve().parents[1]
FIGUR_KLASORU = KOK / "Figures"
DENETIM_KLASORU = FIGUR_KLASORU / "denetim"
ALTYAZI_KLASORU = FIGUR_KLASORU / "altyazi_parcalari"
VERI_KLASORU = KOK / "R_Data ve Python Data" / "figur_verileri"
SAYILAR_YOLU = KOK / "Results" / "sayilar.json"
ETIKET_YOLU = KOK / "Codes" / "etiketler.json"
SUPPLEMENTARY_LISTESI = KOK / "Results" / "Supplementary" / "supplementary_listesi.csv"
FONT_KLASORU = KOK / "Codes" / "fonts" / "IBMPlexSans"
FONT_AILESI = "IBM Plex Sans"
FONT_DOSYALARI = {
    "normal": FONT_KLASORU / "IBMPlexSans-Regular.ttf",
    "medium": FONT_KLASORU / "IBMPlexSans-Medium.ttf",
    "semibold": FONT_KLASORU / "IBMPlexSans-SemiBold.ttf",
    "bold": FONT_KLASORU / "IBMPlexSans-Bold.ttf",
}
FONT_LISANSI = FONT_KLASORU / "OFL.txt"

MM = 1 / 25.4
GENISLIK_TAM_MM = 180.0
GENISLIK_DAR_MM = 138.0
DPI = 600
EN_KUCUK_PT = 7.0

PUNTO = {
    "eksen": 7.5,
    "tik": 7.0,
    "lejant": 7.0,
    "not": 7.0,
    "seri_etiketi": 7.5,
    "panel": 10.0,
}
AGIRLIK = {"metin": "normal", "vurgu": "medium", "panel": "semibold"}
CIZGI = {
    "cerceve": 0.7,
    "tik": 0.6,
    "tik_boy": 2.6,
    "egri": 1.7,
    "aralik": 1.5,
    "aralik_kalin": 2.2,
    "sifir": 0.9,
    "kilavuz": 0.55,
    "kaydirma": 0.55,
    "isaret_kenar": 0.5,
    "bos_isaret_kenar": 0.9,
}
ISARET_BOYU = {"ana": 5.0, "egri": 4.0, "kucuk": 3.4, "en_kucuk": 2.8}
BANT_SAYDAMLIK = {"es": 0.22, "anket": 0.16}

RENK = {
    "wife": "#1B2F78",
    "husband": "#DE9400",
    "difference": "#B0122C",
    "share_wife": "#B0122C",
    "survey": {"gyka": "#B0122C", "tsa": "#E15288", "typa": "#FB9676"},
    "income": ["#E2F2E9", "#A6D9BE", "#5CB38D", "#23855C", "#0B5639"],
    "deprivation": {"not_deprived": "#D4BFE1", "deprived": "#8572D9"},
    "ink": "#1E2230",
    "grid": "#E4E6EC",
    "zero": "#3A3F4E",
    "zemin": "#FFFFFF",
}
ISARET = {"wife": "o", "husband": "s", "difference": "D", "gyka": "D", "tsa": "^", "typa": "v", "gyka50": "D"}
ISARET.update({"all_couples": "D", "not_deprived": "h", "deprived": "h"})
CIZGI_TIPI = {
    "wife": "-",
    "husband": (0, (5.0, 2.0)),
    "difference": "-",
    "gyka": "-",
    "tsa": (0, (5.5, 2.2)),
    "typa": (0, (1.2, 1.6)),
    "kaydirma": (0, (0.8, 1.6)),
    "sabit_ekleme": (0, (4.0, 1.4, 1.0, 1.4)),
}
ANLAM = {
    "wife": "Wives: ink navy, circle, solid line",
    "husband": "Husbands: saffron, square, dashed line, dark marker edge",
    "difference": "Within-couple difference and share with the wife as the spouse with obesity: crimson accent",
    "survey": "SILC 2025 dark (accent), Health Survey 2022 mid, Older Persons Survey 2023 light; diamond, triangle, inverted triangle; solid, long dash, dotted",
    "income": "Income groups: emerald ramp, lowest to highest",
    "deprivation": "Meal-affordability deprivation: light violet (not deprived), deep violet (deprived)",
}

EKSI = "\u2212"
EN_DASH = "\u2013"


def sayi(x, nd=2, arti=False):
    if x is None or (isinstance(x, float) and np.isnan(x)):
        return ""
    yuv = round(abs(float(x)), nd)
    s = f"{yuv:.{nd}f}"
    tam, _, ond = s.partition(".")
    if len(tam) >= 5:
        parca = []
        while len(tam) > 3:
            parca.insert(0, tam[-3:])
            tam = tam[:-3]
        parca.insert(0, tam)
        tam = ",".join(parca)
    govde = tam + ("." + ond if ond else "")
    if float(x) < 0 and yuv != 0:
        return EKSI + govde
    if arti and float(x) > 0 and yuv != 0:
        return "+" + govde
    return govde


def aralik(a, b, nd=2):
    if float(a) < 0 or float(b) < 0:
        return f"{sayi(a, nd)} to {sayi(b, nd)}"
    return f"{sayi(a, nd)}{EN_DASH}{sayi(b, nd)}"


def eksen_bicimi(nd):
    return FuncFormatter(lambda v, p: sayi(v, nd))


def bicim_sinamasi():
    beklenen = [
        (sayi(7037, 0), "7037"),
        (sayi(9663, 0), "9663"),
        (sayi(1000, 0), "1000"),
        (sayi(19647, 0), "19,647"),
        (sayi(19204, 0), "19,204"),
        (sayi(123456, 0), "123,456"),
        (sayi(-3.25), EKSI + "3.25"),
        (sayi(0.157, 3), "0.157"),
        (sayi(-0.0001, 2), "0.00"),
        (sayi(0.4, 2, arti=True), "+0.40"),
        (aralik(0.607, 0.707, 3), "0.607" + EN_DASH + "0.707"),
        (aralik(-3.25, -2.59), EKSI + "3.25 to " + EKSI + "2.59"),
        (aralik(-0.07, 0.61), EKSI + "0.07 to 0.61"),
    ]
    for g, b in beklenen:
        if g != b:
            raise AssertionError(f"sayı biçimi tutmadı: {g!r} yerine {b!r}")
    return len(beklenen)


_ETIKET = None
_SAYILAR = None


def etiketler(yeniden=False):
    global _ETIKET
    if _ETIKET is None or yeniden:
        _ETIKET = json.loads(ETIKET_YOLU.read_text(encoding="utf-8"))
    return _ETIKET


def et(yol):
    d = etiketler()
    for parca in yol.split("."):
        if not isinstance(d, dict) or parca not in d:
            raise KeyError(f"etiketler.json içinde yok: {yol}")
        d = d[parca]
    return d


def sayilar():
    global _SAYILAR
    if _SAYILAR is None:
        _SAYILAR = json.loads(SAYILAR_YOLU.read_text(encoding="utf-8"))
    return _SAYILAR


def supplementary_numaralari():
    with SUPPLEMENTARY_LISTESI.open(encoding="utf-8", newline="") as f:
        return {r["id"]: r["numara"] for r in csv.DictReader(f)}


def atif_coz(metin):
    numaralar = supplementary_numaralari()
    for kimlik, numara in numaralar.items():
        metin = metin.replace("{{N:" + kimlik + "}}", numara)
    if "{{" in metin:
        raise KeyError(f"çözülemeyen tablo göndermesi: {metin}")
    return metin


def font_kaydet():
    for agirlik, yol in FONT_DOSYALARI.items():
        if not yol.exists():
            raise FileNotFoundError(f"font dosyası yok: {yol}")
        font_manager.fontManager.addfont(str(yol))
    if not FONT_LISANSI.exists():
        raise FileNotFoundError(f"font lisansı yok: {FONT_LISANSI}")
    for agirlik, yol in FONT_DOSYALARI.items():
        bulunan = font_manager.findfont(font_manager.FontProperties(family=FONT_AILESI, weight=agirlik), fallback_to_default=False)
        if Path(bulunan).resolve() != yol.resolve():
            raise RuntimeError(f"{FONT_AILESI} {agirlik} beklenen dosyaya çözülmedi: {bulunan}")


def stil_kur():
    font_kaydet()
    r = RENK
    plt.rcParams.update({
        "font.family": [FONT_AILESI],
        "font.weight": "normal",
        "font.size": PUNTO["eksen"],
        "axes.titlesize": PUNTO["eksen"],
        "axes.labelsize": PUNTO["eksen"],
        "xtick.labelsize": PUNTO["tik"],
        "ytick.labelsize": PUNTO["tik"],
        "legend.fontsize": PUNTO["lejant"],
        "axes.unicode_minus": True,
        "mathtext.fontset": "custom",
        "mathtext.rm": FONT_AILESI,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
        "svg.fonttype": "none",
        "axes.edgecolor": r["ink"],
        "axes.labelcolor": r["ink"],
        "text.color": r["ink"],
        "xtick.color": r["ink"],
        "ytick.color": r["ink"],
        "axes.linewidth": CIZGI["cerceve"],
        "xtick.major.width": CIZGI["tik"],
        "ytick.major.width": CIZGI["tik"],
        "xtick.major.size": CIZGI["tik_boy"],
        "ytick.major.size": CIZGI["tik_boy"],
        "xtick.direction": "out",
        "ytick.direction": "out",
        "axes.prop_cycle": matplotlib.cycler(color=[r["ink"]]),
        "axes.facecolor": r["zemin"],
        "figure.facecolor": r["zemin"],
        "savefig.facecolor": r["zemin"],
        "figure.dpi": 100,
        "savefig.dpi": DPI,
        "lines.solid_capstyle": "round",
        "legend.frameon": False,
        "axes.spines.top": True,
        "axes.spines.right": True,
        "axes.spines.left": True,
        "axes.spines.bottom": True,
    })


def cerceve(ax, kilavuz_y=True, kilavuz_x=False):
    for s in ax.spines.values():
        s.set_visible(True)
        s.set_color(RENK["ink"])
        s.set_linewidth(CIZGI["cerceve"])
    if kilavuz_y:
        ax.grid(axis="y", color=RENK["grid"], lw=CIZGI["kilavuz"], zorder=0)
    if kilavuz_x:
        ax.grid(axis="x", color=RENK["grid"], lw=CIZGI["kilavuz"], zorder=0)
    ax.set_axisbelow(True)


def panel_etiketi(fig, x_mm, y_mm, harf, yukseklik_mm, genislik_mm=GENISLIK_TAM_MM):
    metin = et(f"figurler.ortak.panel.{harf}")
    fig.text(x_mm / genislik_mm, y_mm / yukseklik_mm, metin, fontsize=PUNTO["panel"], fontweight=AGIRLIK["panel"], ha="left", va="bottom")


def kaydet(fig, ad):
    FIGUR_KLASORU.mkdir(parents=True, exist_ok=True)
    png = FIGUR_KLASORU / f"{ad}.png"
    tif = FIGUR_KLASORU / f"{ad}.tif"
    pdf = FIGUR_KLASORU / f"{ad}.pdf"
    fig.savefig(pdf, metadata={"Creator": None, "Producer": None, "CreationDate": None})
    tampon = io.BytesIO()
    fig.savefig(tampon, format="png", dpi=DPI, metadata={"Software": None})
    tampon.seek(0)
    with Image.open(tampon) as im:
        rgb = im.convert("RGB")
    rgb.save(png, format="PNG", dpi=(DPI, DPI), optimize=True)
    rgb.save(tif, compression="tiff_lzw", dpi=(DPI, DPI))
    return {"png": png, "tif": tif, "pdf": pdf}


def _dogrusal(h):
    c = int(h[1:3], 16) / 255, int(h[3:5], 16) / 255, int(h[5:7], 16) / 255
    return [x / 12.92 if x <= 0.04045 else ((x + 0.055) / 1.055) ** 2.4 for x in c]


def bagil_parlaklik(h):
    r, g, b = _dogrusal(h)
    return 0.2126 * r + 0.7152 * g + 0.0722 * b


def kontrast(h1, h2):
    a, b = sorted([bagil_parlaklik(h1), bagil_parlaklik(h2)], reverse=True)
    return (a + 0.05) / (b + 0.05)


def yazi_rengi(zemin):
    return RENK["ink"] if kontrast(zemin, RENK["ink"]) >= kontrast(zemin, "#FFFFFF") else "#FFFFFF"


def gelir_rampasi(k):
    duraklar = RENK["income"]
    if k == len(duraklar):
        return list(duraklar)
    rgb = np.array([[int(h[i:i + 2], 16) for i in (1, 3, 5)] for h in duraklar], dtype=float)
    t = np.linspace(0, len(duraklar) - 1, k)
    cikti = []
    for x in t:
        i = min(int(np.floor(x)), len(duraklar) - 2)
        f = x - i
        c = (1 - f) * rgb[i] + f * rgb[i + 1]
        cikti.append("#" + "".join(f"{int(round(v)):02X}" for v in c))
    return cikti


def gelir_cipleri(ax, renkler, puan=None):
    for etiket, renk in zip(ax.get_xticklabels(), renkler):
        etiket.set_color(yazi_rengi(renk))
        etiket.set_bbox(dict(boxstyle="round,pad=0.22,rounding_size=0.25", fc=renk, ec="none"))
        if puan:
            etiket.set_fontsize(puan)


def iz_denetimi(yollar):
    sonuc = {}
    with Image.open(yollar["png"]) as im:
        metin = {k: v for k, v in im.info.items() if k not in ("dpi",)}
        sonuc["png_metin_ust_verisi"] = sorted(metin.keys())
        sonuc["png_dpi"] = tuple(round(v) for v in im.info.get("dpi", (0, 0)))
        sonuc["png_boyut"] = im.size
    with Image.open(yollar["tif"]) as im:
        sonuc["tif_yazilim_etiketi"] = str(im.tag_v2.get(305, "")) + str(im.tag_v2.get(270, ""))
        sonuc["tif_dpi"] = tuple(round(float(v)) for v in im.info.get("dpi", (0, 0)))
        sonuc["tif_kip"] = im.mode
    b = yollar["pdf"].read_bytes()
    bas = b[:4096].lower() + b[-8192:].lower()
    sonuc["pdf_uretici_izi"] = [x.decode() for x in (b"matplotlib", b"python", b"cairo", b"reportlab", b"ghostscript", b"/creator", b"/producer", b"/creationdate") if x in bas]
    return sonuc


class _FontKaydi(logging.Handler):
    def __init__(self):
        super().__init__()
        self.mesajlar = []

    def emit(self, record):
        self.mesajlar.append(record.getMessage())


@contextmanager
def font_uyari_kaydi():
    kayit = _FontKaydi()
    lg = logging.getLogger("matplotlib.font_manager")
    eski = lg.level
    lg.addHandler(kayit)
    lg.setLevel(logging.WARNING)
    with warnings.catch_warnings(record=True) as uyarilar:
        warnings.simplefilter("always")
        kutu = {"mesajlar": kayit.mesajlar, "uyarilar": uyarilar}
        yield kutu
    lg.removeHandler(kayit)
    lg.setLevel(eski)
    kutu["sorunlar"] = kayit.mesajlar + [str(u.message) for u in uyarilar if "glyph" in str(u.message).lower() or "font" in str(u.message).lower()]


def gorunur_metinler(fig):
    for t in fig.findobj(Text):
        if t.get_visible() and t.get_text().strip():
            yield t


def punto_denetimi(fig):
    boyutlar = [(t.get_fontsize(), t.get_text().replace("\n", " ")[:50]) for t in gorunur_metinler(fig)]
    kucuk = [b for b in boyutlar if b[0] < EN_KUCUK_PT - 1e-9]
    return {"metin_sayisi": len(boyutlar), "en_kucuk_pt": min(b[0] for b in boyutlar), "kucuk": kucuk}


def font_denetimi(fig):
    beklenen = {str(p.resolve()) for p in FONT_DOSYALARI.values()}
    yollar = set()
    for t in gorunur_metinler(fig):
        yollar.add(str(Path(font_manager.findfont(t.get_fontproperties(), fallback_to_default=False)).resolve()))
    disarida = sorted(yollar - beklenen)
    return {"kullanilan": sorted(Path(y).name for y in yollar), "beklenmeyen": disarida}


def pdf_font_gomme(pdf):
    cikti = subprocess.run(["pdffonts", str(pdf)], capture_output=True, text=True, check=True).stdout
    satirlar = cikti.splitlines()[2:]
    fontlar = []
    for s in satirlar:
        p = s.split()
        if len(p) < 7:
            continue
        ad = p[0]
        emb = p[-5]
        fontlar.append({"ad": ad, "gomulu": emb == "yes", "plex": "IBMPlexSans" in ad})
    return {
        "fontlar": fontlar,
        "hepsi_gomulu": bool(fontlar) and all(f["gomulu"] for f in fontlar),
        "yalniz_plex": bool(fontlar) and all(f["plex"] for f in fontlar),
        "ham": cikti,
    }


IC_LISTE = Path(__file__).resolve().parent / "denetim" / "yasak_sozcukler.json"


def ic_liste_oku(*anahtarlar):
    if not IC_LISTE.exists():
        return []
    veri = json.loads(IC_LISTE.read_text(encoding="utf-8"))
    return ["".join(p) for a in anahtarlar for p in veri.get(a, [])]


YASAK_SOZCUKLER = [
    r"\beffects?\b", r"\bcaused?\b", r"\bincreased\b", r"\bmonotonic", r"linear decline", r"no difference",
    r"\bdiet\b", r"\bintake\b", r"diet quality", r"food insecurity", r"self-reported by each",
] + ic_liste_oku("surec_desenleri", "yayin_yeri", "arac_adi")
IZINLI_IFADELER = ["Design effect that would overturn the result"]
IC_ADLAR = [r"\bdep\b", r"\bsira\b", r"\bbki_k\b", r"\bq5\b", r"shift_\d", r"\bdeprivation_\w+", r"_kg_m2"]


def sayi_yazim_taramasi(metin):
    return {
        "rakam_arasi_tire": re.findall(r"\d-\d", metin),
        "eksi_yerine_tire": re.findall(r"(?:^|[\s(\[])-\d", metin, flags=re.M),
        "virgullu_dort_basamak": re.findall(r"(?<![\d,])\d,\d{3}(?![\d,])", metin),
        "virgulsuz_bes_basamak": re.findall(r"(?<![\d.,])\d{5,}(?![\d,])", metin),
    }


def sozcuk_taramasi(metin):
    for izinli in IZINLI_IFADELER:
        metin = metin.replace(izinli, "")
    bulunan = []
    for desen in YASAK_SOZCUKLER + IC_ADLAR:
        bulunan += re.findall(desen, metin, flags=re.I)
    return bulunan


def pdf_metin_taramasi(pdf):
    metin = subprocess.run(["pdftotext", "-raw", str(pdf), "-"], capture_output=True, text=True, check=True).stdout
    sonuc = {"eksi_sayisi": metin.count(EKSI), "en_dash_sayisi": metin.count(EN_DASH), "sozcuk": sozcuk_taramasi(metin)}
    sonuc.update(sayi_yazim_taramasi(metin))
    return sonuc


def figur_denetimi(fig, yollar, font_kutusu):
    return {
        "bicim_sinamasi": bicim_sinamasi(),
        "punto": punto_denetimi(fig),
        "font": font_denetimi(fig),
        "font_uyarilari": font_kutusu.get("sorunlar", []),
        "iz": iz_denetimi(yollar),
        "pdf_font": pdf_font_gomme(yollar["pdf"]),
        "pdf_metin": pdf_metin_taramasi(yollar["pdf"]),
    }
