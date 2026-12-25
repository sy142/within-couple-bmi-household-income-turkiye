import json
import os
import re
import sys
import shutil
import zipfile
import tempfile

if len(sys.argv) < 2:
    sys.exit("Kullanim: python docx_ek_izi_temizle.py <belge.docx ya da klasor>")
HEDEF = sys.argv[1]
if os.path.isfile(HEDEF):
    KLASOR, ADLAR = os.path.split(os.path.abspath(HEDEF))[0], [os.path.basename(HEDEF)]
else:
    KLASOR, ADLAR = HEDEF, [a for a in sorted(os.listdir(HEDEF)) if a.endswith(".docx") and not a.startswith("~$")]
EKLENTI = "word/webextensions/"
IC_LISTE = os.path.join(os.path.dirname(os.path.abspath(__file__)), os.pardir, "denetim", "yasak_sozcukler.json")


def ic_adlar():
    try:
        with open(IC_LISTE, encoding="utf-8") as f:
            return ["".join(p) for p in json.load(f).get("eklenti_adlari", [])]
    except (OSError, ValueError):
        return []


IC_ADLAR = ic_adlar()
GENEL = r"[A-Za-z0-9_-]+\.fileId"
OZEL_AD = "|".join([GENEL] + [re.escape(a) for a in IC_ADLAR])
DESEN = re.compile(OZEL_AD, re.I)
GOVDE_DESENI = re.compile("|".join(re.escape(a) for a in IC_ADLAR), re.I) if IC_ADLAR else None
METIN = re.compile(r"<w:t(?: [^>]*)?>[^<]*</w:t>")


def rels_temizle(xml):
    return re.sub(r'<Relationship [^>]*(?:webextensiontaskpanes|Target="[^"]*webextensions/)[^>]*/>', "", xml)


def tipler_temizle(xml):
    return re.sub(r'<Override PartName="/word/webextensions/[^"]*"[^>]*/>', "", xml)


def ozel_temizle(xml):
    return re.sub(r'<property [^>]*name="[^"]*(?:%s)[^"]*"[^>]*>.*?</property>' % OZEL_AD, "", xml, flags=re.I | re.S)


def izleri_bul(z):
    bulunan = []
    for p in z.namelist():
        if p.endswith("/") or not p.endswith((".xml", ".rels")):
            continue
        metin = z.read(p).decode("utf-8", "replace")
        if p.startswith(EKLENTI) or "webextension" in metin:
            bulunan.append((p, "eklenti", ""))
        govdesiz = METIN.sub("", metin)
        for m in DESEN.finditer(govdesiz):
            bulunan.append((p, "metadata", govdesiz[max(0, m.start() - 100):m.end() + 100]))
    return bulunan


def govde_eslesmesi(z):
    if GOVDE_DESENI is None:
        return "atlandi (ic liste yok)"
    sayi = 0
    for p in z.namelist():
        if p.startswith("word/") and p.endswith(".xml"):
            sayi += sum(len(GOVDE_DESENI.findall(t)) for t in METIN.findall(z.read(p).decode("utf-8", "replace")))
    return sayi


def temizle(ad):
    yol = os.path.join(KLASOR, ad)
    if os.path.exists(os.path.join(KLASOR, "~$" + ad[2:])) and os.path.getmtime(os.path.join(KLASOR, "~$" + ad[2:])) > os.path.getmtime(yol):
        print(f"ATLANDI (Word'de acik olabilir): {ad}")
        return
    with zipfile.ZipFile(yol) as z:
        once = izleri_bul(z)
        govde = govde_eslesmesi(z)
    print(f"\n=== {ad}")
    print(f"  metin icinde arac adi: {govde} (dokunulmadi)")
    if not once:
        print("  metadata izi yok")
        return
    for p, tur, baglam in once:
        print(f"  ONCE [{tur}] {p} {baglam}")
    st = os.stat(yol)
    fd, gecici = tempfile.mkstemp(suffix=".docx", dir=KLASOR)
    os.close(fd)
    with zipfile.ZipFile(yol) as zin, zipfile.ZipFile(gecici, "w") as zout:
        for bilgi in zin.infolist():
            if bilgi.filename.startswith(EKLENTI):
                continue
            veri = zin.read(bilgi.filename)
            if bilgi.filename.endswith(".rels"):
                veri = rels_temizle(veri.decode("utf-8")).encode("utf-8")
            elif bilgi.filename == "[Content_Types].xml":
                veri = tipler_temizle(veri.decode("utf-8")).encode("utf-8")
            elif bilgi.filename == "docProps/custom.xml":
                veri = ozel_temizle(veri.decode("utf-8")).encode("utf-8")
            zout.writestr(bilgi, veri, compress_type=bilgi.compress_type)
    with zipfile.ZipFile(gecici) as z:
        if z.testzip() is not None:
            os.remove(gecici)
            raise RuntimeError(f"bozuk zip: {ad}")
        sonra = izleri_bul(z)
    shutil.copyfile(gecici, yol)
    os.remove(gecici)
    os.utime(yol, (st.st_atime, st.st_mtime))
    if sonra:
        for p, tur, baglam in sonra:
            print(f"  KALDI [{tur}] {p} {baglam}")
    else:
        print("  temizlendi, metadata izi kalmadi")


for ad in ADLAR:
    temizle(ad)
