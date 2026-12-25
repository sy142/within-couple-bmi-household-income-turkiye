import csv
import json
import sys
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import figur_stili as fs
import figur_denetim as fd
from figur_modulleri import figure1, figure2, figure3

MODULLER = {1: figure1, 2: figure2, 3: figure3}
ESLEME_YOLU = fs.KOK / "Results" / "denetim" / "figur_kaynak_eslemesi.csv"
ESLEME_ALANLARI = ["figure", "part", "text", "source_type", "sayilar_key", "field", "sayilar_rounded", "label_path"]


def denetim_yaz(s, pano, sure):
    d = s["denetim"]
    p = d["punto"]
    f = d["font"]
    g = d["pdf_font"]
    m = d["pdf_metin"]
    iz = d["iz"]
    etiket_metni = json.dumps(fs.et(f"figurler.figure{s['no']}"), ensure_ascii=False).replace("\\n", " ")
    taranan = s["altyazi"] + "\n" + etiket_metni
    yazim = fs.sayi_yazim_taramasi(taranan)
    sozcuk = fs.sozcuk_taramasi(taranan)
    satirlar = [
        f"# {s['ad']} denetimi",
        "",
        f"- Dosyalar: {', '.join(Path(v).name for v in s['yollar'].values())}; boyut {fs.sayi(s['boyut_mm'][0], 0)} × {fs.sayi(s['boyut_mm'][1], 0)} mm; PNG {iz['png_boyut'][0]} × {iz['png_boyut'][1]} piksel, {iz['png_dpi'][0]} dpi; TIFF {iz['tif_kip']}, {iz['tif_dpi'][0]} dpi",
        f"- Süre: {sure:.1f} sn",
        f"- Sayı biçimi sınaması: {d['bicim_sinamasi']} denetim tuttu",
        f"- Veri tutarlılığı (figür verisi ile sayilar.json): {d.get('veri_tutarliligi', 0)} denetim tuttu",
        f"- Metin nesnesi: {p['metin_sayisi']}; en küçük punto {p['en_kucuk_pt']}; {fs.sayi(fs.EN_KUCUK_PT, 0)} pt altı: {len(p['kucuk'])}",
        f"- Kullanılan font dosyaları: {', '.join(f['kullanilan'])}; beklenmeyen: {len(f['beklenmeyen'])}; font ve glif uyarısı: {len(d['font_uyarilari'])}",
        f"- PDF fontları: {', '.join(x['ad'] for x in g['fontlar'])}; hepsi gömülü: {'evet' if g['hepsi_gomulu'] else 'HAYIR'}; yalnız IBM Plex Sans: {'evet' if g['yalniz_plex'] else 'HAYIR'}",
        f"- PDF metni: eksi (U+2212) {m['eksi_sayisi']}, en dash {m['en_dash_sayisi']}; rakam arası kısa çizgi {len(m['rakam_arasi_tire'])}; eksi yerine kısa çizgi {len(m['eksi_yerine_tire'])}; virgüllü dört basamak {len(m['virgullu_dort_basamak'])}; virgülsüz beş basamak {len(m['virgulsuz_bes_basamak'])}",
        f"- PDF metninde yasak sözcük ya da iç ad: {len(m['sozcuk'])} {m['sozcuk'] or ''}",
        f"- Altyazı ve etiket taraması: sayı yazımı {sum(len(v) for v in yazim.values())} isabet {yazim if any(yazim.values()) else ''}; yasak sözcük ya da iç ad {len(sozcuk)} {sozcuk or ''}",
        f"- Üretim izi: PNG metin üst verisi {iz['png_metin_ust_verisi'] or 'yok'}; TIFF yazılım etiketi {iz['tif_yazilim_etiketi'] or 'yok'}; PDF {iz['pdf_uretici_izi'] or 'yok'}",
        f"- Renk körlüğü ve gri tonlama panosu: {Path(pano).name}",
    ]
    hata = []
    if p["kucuk"]:
        hata.append("7 pt altı yazı")
    if f["beklenmeyen"] or d["font_uyarilari"]:
        hata.append("font düşmesi ya da uyarı")
    if not (g["hepsi_gomulu"] and g["yalniz_plex"]):
        hata.append("PDF font gömme")
    if m["rakam_arasi_tire"] or m["eksi_yerine_tire"] or m["virgullu_dort_basamak"] or m["virgulsuz_bes_basamak"]:
        hata.append("PDF sayı yazımı")
    if iz["png_metin_ust_verisi"] or iz["tif_yazilim_etiketi"] or iz["pdf_uretici_izi"]:
        hata.append("üretim izi")
    if m["sozcuk"] or sozcuk:
        hata.append("yasak sözcük ya da iç ad")
    if any(yazim.values()):
        hata.append("altyazı ya da etiket sayı yazımı")
    satirlar.append(f"- Sonuç: {'HATA: ' + '; '.join(hata) if hata else 'temiz'}")
    (fs.DENETIM_KLASORU / f"{s['ad']}_denetim.md").write_text("\n".join(satirlar) + "\n", encoding="utf-8")
    print("\n".join(satirlar))
    return hata


def esleme_yaz(yeni, figurler):
    eski = []
    if ESLEME_YOLU.exists():
        with ESLEME_YOLU.open(encoding="utf-8", newline="") as f:
            eski = [r for r in csv.DictReader(f) if r["figure"] not in figurler]
    ESLEME_YOLU.parent.mkdir(parents=True, exist_ok=True)
    with ESLEME_YOLU.open("w", encoding="utf-8", newline="") as f:
        w = csv.DictWriter(f, fieldnames=ESLEME_ALANLARI)
        w.writeheader()
        for r in sorted(eski + yeni, key=lambda r: r["figure"]):
            w.writerow({k: r.get(k, "") for k in ESLEME_ALANLARI})


def altyazilari_birlestir():
    parcalar = []
    for no in sorted(MODULLER):
        yol = fs.ALTYAZI_KLASORU / f"figure{no}.md"
        if yol.exists():
            parcalar.append(yol.read_text(encoding="utf-8").strip())
    (fs.FIGUR_KLASORU / "figur_altyazilari.md").write_text("# Figure captions\n\n" + "\n\n".join(parcalar) + "\n", encoding="utf-8")
    return len(parcalar)


def main(numaralar):
    t0 = time.time()
    fs.DENETIM_KLASORU.mkdir(parents=True, exist_ok=True)
    fd.palet_raporu_yaz()
    hatalar = {}
    yeni_esleme = []
    calisan = []
    for no in numaralar:
        t = time.time()
        s = MODULLER[no].ciz()
        if s is None:
            continue
        pano = fd.renk_panosu(s["yollar"]["png"], s["ad"])
        hatalar[s["ad"]] = denetim_yaz(s, pano, time.time() - t)
        yeni_esleme += s["esleme"]
        calisan.append(s["ad"])
    esleme_yaz(yeni_esleme, calisan)
    n = altyazilari_birlestir()
    print(f"Altyazı parçası: {n}; toplam süre {time.time() - t0:.1f} sn")
    if any(hatalar.values()):
        sys.exit(1)


if __name__ == "__main__":
    main([int(x) for x in sys.argv[1:]] or sorted(MODULLER))
