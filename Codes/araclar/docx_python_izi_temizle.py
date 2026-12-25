import os
import re
import sys
import shutil
import hashlib
import zipfile
import tempfile
from datetime import datetime, timezone

import docx

RESIM_ADI = os.environ.get("RESIM_ADI", "Resim")
SABLON = os.path.join(os.path.dirname(docx.__file__), "templates", "default.docx")
A = "http://schemas.openxmlformats.org/drawingml/2006/main"
PIC = "http://schemas.openxmlformats.org/drawingml/2006/picture"
A14 = "http://schemas.microsoft.com/office/drawing/2010/main"
INLINE = re.compile(r"<wp:inline\b[^>]*>.*?</wp:inline>", re.S)


def sablon_onizleme_md5():
    with zipfile.ZipFile(SABLON) as z:
        return hashlib.md5(z.read("docProps/thumbnail.jpeg")).hexdigest()


def sablon_rsidleri():
    with zipfile.ZipFile(SABLON) as z:
        ayar = z.read("word/settings.xml").decode("utf-8")
    kok = re.search(r'<w:rsidRoot w:val="([0-9A-F]+)"', ayar).group(1)
    return kok, set(re.findall(r'<w:rsid w:val="([0-9A-F]+)"', ayar))


SABLON_KOK, SABLON_RSID = sablon_rsidleri()


def rsid_sablonlu_mu(ayar):
    m = re.search(r'<w:rsidRoot w:val="([0-9A-F]+)"', ayar)
    return m is not None and m.group(1) == SABLON_KOK


def rsid_duzelt(ayar, govde):
    if not rsid_sablonlu_mu(ayar):
        return ayar, govde
    sayim = {}
    for v in re.findall(r'w:rsidR="([0-9A-F]+)"', govde):
        if v not in SABLON_RSID:
            sayim[v] = sayim.get(v, 0) + 1
    if not sayim:
        return ayar, govde
    yeni_kok = max(sayim, key=sayim.get)
    ayar = re.sub(r'<w:rsid w:val="([0-9A-F]+)"/>', lambda m: "" if m.group(1) in SABLON_RSID else m.group(0), ayar)
    ayar = ayar.replace(f'<w:rsidRoot w:val="{SABLON_KOK}"/>', f'<w:rsidRoot w:val="{yeni_kok}"/>')
    govde = re.sub(r'(w:rsid[A-Za-z]*=")([0-9A-F]+)(")', lambda m: m.group(1) + (yeni_kok if m.group(2) in SABLON_RSID else m.group(2)) + m.group(3), govde)
    return ayar, govde


def python_resmi_mi(xml):
    m = re.search(r'<pic:cNvPr id="(\d+)" name="([^"]*)"', xml)
    return m is not None and (m.group(1) == "0" or re.search(r"\.(png|jpe?g|tiff?|gif|bmp|emf|wmf)$", m.group(2), re.I))


def word_resmi(xml, no):
    cx, cy = re.search(r'<wp:extent cx="(\d+)" cy="(\d+)"', xml).groups()
    rid = re.search(r'r:embed="([^"]+)"', xml).group(1)
    wp14 = " ".join(re.findall(r'wp14:(?:anchorId|editId)="[^"]*"', xml))
    acilis = '<wp:inline distT="0" distB="0" distL="0" distR="0"' + (" " + wp14 if wp14 else "") + ">"
    ad = f"{RESIM_ADI} {no}"
    return (f'{acilis}<wp:extent cx="{cx}" cy="{cy}"/><wp:effectExtent l="0" t="0" r="0" b="0"/>'
            f'<wp:docPr id="{no}" name="{ad}"/><wp:cNvGraphicFramePr><a:graphicFrameLocks xmlns:a="{A}" noChangeAspect="1"/>'
            f'</wp:cNvGraphicFramePr><a:graphic xmlns:a="{A}"><a:graphicData uri="{PIC}"><pic:pic xmlns:pic="{PIC}">'
            f'<pic:nvPicPr><pic:cNvPr id="{no}" name="{ad}"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill>'
            f'<a:blip r:embed="{rid}"><a:extLst><a:ext uri="{{28A0092B-C50C-407E-A947-70E740481C1C}}">'
            f'<a14:useLocalDpi xmlns:a14="{A14}" val="0"/></a:ext></a:extLst></a:blip><a:stretch><a:fillRect/></a:stretch>'
            f'</pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="{cx}" cy="{cy}"/></a:xfrm>'
            f'<a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline>')


def govde_duzelt(xml):
    sayac = {"no": 0, "degisen": 0}

    def degistir(m):
        sayac["no"] += 1
        if not python_resmi_mi(m.group(0)):
            return m.group(0)
        sayac["degisen"] += 1
        return word_resmi(m.group(0), sayac["no"])

    return INLINE.sub(degistir, xml), sayac["degisen"]


def w3c(ts):
    return datetime.fromtimestamp(ts, tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:00Z")


def core_duzelt(xml, st):
    for ad, ts in (("dcterms:created", st.st_birthtime), ("dcterms:modified", st.st_mtime)):
        m = re.search(rf"<{ad}[^>]*>([^<]*)</{ad}>", xml)
        if m and m.group(1)[:4] == "2013":
            xml = xml.replace(m.group(0), m.group(0).replace(m.group(1), w3c(ts)))
    return xml


def izler(z, onizleme_md5):
    bulunan = []
    adlar = z.namelist()
    govde = z.read("word/document.xml").decode("utf-8")
    n = sum(1 for m in INLINE.finditer(govde) if python_resmi_mi(m.group(0)))
    if n:
        bulunan.append(f"python-docx ile eklenmis resim: {n}")
    core = z.read("docProps/core.xml").decode("utf-8")
    if re.search(r"<dcterms:(created|modified)[^>]*>2013", core):
        bulunan.append("python-docx sablon tarihi (2013)")
    if "docProps/thumbnail.jpeg" in adlar and hashlib.md5(z.read("docProps/thumbnail.jpeg")).hexdigest() == onizleme_md5:
        bulunan.append("python-docx sablonunun bos sayfa onizlemesi")
    ayar = z.read("word/settings.xml").decode("utf-8")
    if rsid_sablonlu_mu(ayar) and re.search(r'w:rsidR="(?!(?:' + "|".join(SABLON_RSID) + r')")[0-9A-F]+"', govde):
        bulunan.append(f"python-docx sablonundan kalan rsid gecmisi (rsidRoot {SABLON_KOK})")
    return bulunan


def isle(yol, onizleme_md5):
    klasor, ad = os.path.split(os.path.abspath(yol))
    kilit = os.path.join(klasor, "~$" + ad[2:])
    if os.path.exists(kilit) and os.path.getmtime(kilit) > os.path.getmtime(yol):
        print(f"ATLANDI (Word'de acik olabilir): {ad}")
        return
    st = os.stat(yol)
    with zipfile.ZipFile(yol) as z:
        once = izler(z, onizleme_md5)
    print(f"\n=== {ad}")
    if not once:
        print("  python-docx izi yok")
        return
    for i in once:
        print(f"  ONCE  {i}")
    onizleme_sil = "python-docx sablonunun bos sayfa onizlemesi" in once
    with zipfile.ZipFile(yol) as z:
        ayar_yeni, govde_yeni = rsid_duzelt(z.read("word/settings.xml").decode("utf-8"),
                                            govde_duzelt(z.read("word/document.xml").decode("utf-8"))[0])
    fd, gecici = tempfile.mkstemp(suffix=".docx", dir=klasor)
    os.close(fd)
    with zipfile.ZipFile(yol) as zin, zipfile.ZipFile(gecici, "w") as zout:
        for bilgi in zin.infolist():
            if onizleme_sil and bilgi.filename == "docProps/thumbnail.jpeg":
                continue
            veri = zin.read(bilgi.filename)
            if bilgi.filename == "word/document.xml":
                veri = govde_yeni.encode("utf-8")
            elif bilgi.filename == "word/settings.xml":
                veri = ayar_yeni.encode("utf-8")
            elif bilgi.filename == "docProps/core.xml":
                veri = core_duzelt(veri.decode("utf-8"), st).encode("utf-8")
            elif onizleme_sil and bilgi.filename == "_rels/.rels":
                veri = re.sub(r'<Relationship [^>]*Target="docProps/thumbnail\.jpeg"[^>]*/>', "", veri.decode("utf-8")).encode("utf-8")
            elif onizleme_sil and bilgi.filename == "[Content_Types].xml":
                metin = veri.decode("utf-8")
                metin = re.sub(r'<Override PartName="/docProps/thumbnail\.jpeg"[^>]*/>', "", metin)
                if not any(a.endswith((".jpeg", ".jpg")) and a != "docProps/thumbnail.jpeg" for a in zin.namelist()):
                    metin = re.sub(r'<Default Extension="jpe?g"[^>]*/>', "", metin)
                veri = metin.encode("utf-8")
            zout.writestr(bilgi, veri, compress_type=bilgi.compress_type)
    with zipfile.ZipFile(gecici) as z:
        if z.testzip() is not None:
            os.remove(gecici)
            raise RuntimeError(f"bozuk zip: {ad}")
        sonra = izler(z, onizleme_md5)
    shutil.copyfile(gecici, yol)
    os.remove(gecici)
    os.utime(yol, (st.st_atime, st.st_mtime))
    if sonra:
        for i in sonra:
            print(f"  KALDI {i}")
    else:
        print("  temizlendi, python-docx izi kalmadi")
    with zipfile.ZipFile(yol) as z:
        core = z.read("docProps/core.xml").decode("utf-8")
    for a in ("dcterms:created", "dcterms:modified"):
        m = re.search(rf"<{a}[^>]*>([^<]*)</{a}>", core)
        print(f"  {a}: {m.group(1) if m else ''}")


md5 = sablon_onizleme_md5()
for yol in sys.argv[1:]:
    isle(yol, md5)
