import datetime as dt
import json
import re
import sys
import zipfile
from pathlib import Path
from xml.sax.saxutils import escape

import docx
from lxml import etree

W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
R = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
W14 = "http://schemas.microsoft.com/office/word/2010/wordml"
NS = {"w": W}
YAZAR = "Salim Yılmaz"
KOK = Path(__file__).resolve().parents[2]
SABLON = KOK / "Article.docx"
SAYFA_GENISLIK = 10466
SAYFA_GENISLIK_YATAY = 15398
BLOK_ESIGI = 25


def q(ad):
    return "{%s}%s" % (W, ad)


def stil_kimlikleri():
    with zipfile.ZipFile(SABLON) as z:
        xml = z.read("word/styles.xml").decode("utf-8")
    idler = re.findall(r'w:styleId="([^"]+)"', xml)

    def bul(son_ek, haric=()):
        adaylar = [i for i in idler if i.endswith(son_ek) and not any(h in i for h in haric)]
        if len(adaylar) != 1:
            raise RuntimeError("Şablonda '%s' ile biten tek stil bulunamadı: %s" % (son_ek, adaylar))
        return adaylar[0]

    return {"baslik": bul("tablecaption", ("one",)), "govde": bul("tablebody"), "dipnot": bul("tablefooter")}


STIL = stil_kimlikleri()


def sablondan_taban(hedef):
    with zipfile.ZipFile(SABLON) as z:
        veri = {i.filename: z.read(i.filename) for i in z.infolist()}
    atilacak = {a for a in veri if a.startswith(("word/header", "word/footer", "word/media/", "docProps/custom.xml"))}
    atilacak |= {"word/_rels/settings.xml.rels"}
    atilacak |= {a for a in veri if a.startswith("word/_rels/header") or a.startswith("word/_rels/footer")}

    belge = etree.fromstring(veri["word/document.xml"])
    govde = belge.find("w:body", NS)
    sect = govde.find("w:sectPr", NS)
    for c in list(govde):
        if c is not sect:
            govde.remove(c)
    for ad in ("headerReference", "footerReference", "lnNumType", "titlePg", "bidi"):
        for e in sect.findall("w:" + ad, NS):
            sect.remove(e)
    veri["word/document.xml"] = etree.tostring(belge, xml_declaration=True, encoding="UTF-8", standalone=True)

    iliskiler = veri["word/_rels/document.xml.rels"].decode("utf-8")
    iliskiler = re.sub(r'<Relationship [^>]*Type="[^"]*/(?:header|footer|image|hyperlink)"[^>]*/>', "", iliskiler)
    veri["word/_rels/document.xml.rels"] = iliskiler.encode("utf-8")

    tipler = veri["[Content_Types].xml"].decode("utf-8")
    tipler = re.sub(r'<Override PartName="/word/(?:header|footer)[^"]*"[^>]*/>', "", tipler)
    tipler = re.sub(r'<Override PartName="/docProps/custom\.xml"[^>]*/>', "", tipler)
    veri["[Content_Types].xml"] = tipler.encode("utf-8")

    kok_iliski = veri["_rels/.rels"].decode("utf-8")
    kok_iliski = re.sub(r'<Relationship [^>]*Target="docProps/custom\.xml"[^>]*/>', "", kok_iliski)
    veri["_rels/.rels"] = kok_iliski.encode("utf-8")

    ayar = veri["word/settings.xml"].decode("utf-8")
    ayar = re.sub(r"<w:attachedTemplate [^>]*/>", "", ayar)
    ayar = re.sub(r'<w:zoom w:percent="\d+"/>', '<w:zoom w:percent="100"/>', ayar)
    ayar = re.sub(r'(<w:themeFontLang w:val=")[^"]*(")', r'\1tr-TR\2', ayar)
    veri["word/settings.xml"] = ayar.encode("utf-8")

    uygulama = veri["docProps/app.xml"].decode("utf-8")
    uygulama = re.sub(r"<Template>.*?</Template>", "", uygulama, flags=re.S)
    uygulama = re.sub(r"<HeadingPairs>.*?</HeadingPairs>", "", uygulama, flags=re.S)
    uygulama = re.sub(r"<TitlesOfParts>.*?</TitlesOfParts>", "", uygulama, flags=re.S)
    veri["docProps/app.xml"] = uygulama.encode("utf-8")

    with zipfile.ZipFile(hedef, "w", zipfile.ZIP_DEFLATED) as z:
        z.writestr("[Content_Types].xml", veri["[Content_Types].xml"])
        for ad, b in veri.items():
            if ad == "[Content_Types].xml" or ad in atilacak:
                continue
            z.writestr(ad, b)


def kayitli_rsid(belge):
    kok = None
    for rel in belge.part.rels.values():
        if rel.reltype.endswith("/settings"):
            xml = rel.target_part.blob.decode("utf-8")
            m = re.search(r'<w:rsidRoot w:val="([0-9A-F]{8})"', xml)
            kok = m.group(1) if m else None
    if not kok:
        raise RuntimeError("settings.xml içinde rsidRoot bulunamadı")
    return kok


def p_xml(metin_parcalari, stil, rsid, ind_sol=None, jc=None, ek_ppr=""):
    ppr = '<w:pPr><w:pStyle w:val="%s"/>%s' % (stil, ek_ppr)
    if ind_sol is not None:
        ppr += '<w:ind w:left="%d"/>' % ind_sol
    if jc:
        ppr += '<w:jc w:val="%s"/>' % jc
    ppr += "</w:pPr>"
    kosular = ""
    for metin, kalin, boyut in metin_parcalari:
        if metin == "":
            continue
        rpr = ""
        if kalin:
            rpr += "<w:b/>"
        if boyut:
            rpr += '<w:sz w:val="%d"/><w:szCs w:val="%d"/>' % (boyut, boyut)
        rpr = "<w:rPr>%s</w:rPr>" % rpr if rpr else ""
        kosular += '<w:r w:rsidRPr="%s">%s<w:t xml:space="preserve">%s</w:t></w:r>' % (rsid, rpr, escape(metin))
    return ('<w:p xmlns:w="%s" w:rsidR="%s" w:rsidRDefault="%s" w:rsidP="%s">%s%s</w:p>'
            % (W, rsid, rsid, rsid, ppr, kosular))


def hucre_xml(genislik, metin, rsid, hiza, kalin=False, span=1, alt_cizgi=False, girinti=0, dikey="center", boyut=18):
    tcpr = '<w:tcW w:w="%d" w:type="dxa"/>' % genislik
    if span > 1:
        tcpr += '<w:gridSpan w:val="%d"/>' % span
    if alt_cizgi:
        tcpr += '<w:tcBorders><w:bottom w:val="single" w:sz="4" w:space="0" w:color="auto"/></w:tcBorders>'
    tcpr += '<w:vAlign w:val="%s"/>' % dikey
    ind = girinti if girinti else None
    p = p_xml([(metin, kalin, boyut)], STIL["govde"], rsid, ind_sol=ind, jc=hiza,
              ek_ppr='<w:spacing w:before="20" w:after="20" w:line="240" w:lineRule="auto"/>')
    p = p.replace(' xmlns:w="%s"' % W, "")
    return "<w:tc><w:tcPr>%s</w:tcPr>%s</w:tc>" % (tcpr, p)


def satir_xml(hucreler, rsid, baslik=False, sonrakiyle=False):
    trpr = "<w:trPr><w:cantSplit/>%s</w:trPr>" % ("<w:tblHeader/>" if baslik else "")
    icerik = "".join(hucreler)
    if sonrakiyle:
        icerik = re.sub(r'(<w:pStyle w:val="[^"]*"/>)', r"\1<w:keepNext/>", icerik)
    return '<w:tr w:rsidR="%s" w:rsidTr="%s">%s%s</w:tr>' % (rsid, rsid, trpr, icerik)


def birlikte_tut(turler, baslik_satiri, esik=BLOK_ESIGI):
    bas = [k for k, t in enumerate(turler) if t in ("bolum", "kolon") and (k == 0 or turler[k - 1] not in ("bolum", "kolon"))]
    if not bas or bas[0] != 0:
        bas = [0] + bas
    sinirlar = bas + [len(turler)]
    tut = [t in ("bolum", "kolon") for t in turler]
    for a, b in zip(sinirlar[:-1], sinirlar[1:]):
        uzunluk = b - a + (baslik_satiri if a == 0 else 0)
        if uzunluk <= esik:
            for k in range(a, b - 1):
                tut[k] = True
    if tut:
        tut[-1] = False
    return tut


def nesne_bolumleri(turler):
    yonetici = []
    guncel = None
    for k, t in enumerate(turler):
        if t == "bolum":
            guncel = None
        elif t == "kolon":
            guncel = k
        yonetici.append(guncel)
    anahtar = [("ust",) if y is None else ("kolon", y) for y in yonetici]
    for k, t in enumerate(turler):
        if t != "kolon":
            continue
        j = k
        while j > 0 and turler[j - 1] == "grup":
            j -= 1
        if j > 0 and turler[j - 1] == "bolum":
            j -= 1
        for i in range(j, k + 1):
            anahtar[i] = ("kolon", k)
    nesneler = []
    for k in range(len(turler)):
        if nesneler and nesneler[-1]["anahtar"] == anahtar[k]:
            nesneler[-1]["son"] = k + 1
        else:
            nesneler.append({"anahtar": anahtar[k], "bas": k, "son": k + 1})
    for x in nesneler:
        x["baslik_son"] = x["anahtar"][1] + 1 if x["anahtar"][0] == "kolon" else x["bas"]
    return nesneler


def tablo_acilisi(gen, ust_kenar=True, alt_kenar=True):
    kenar = ""
    if ust_kenar:
        kenar += '<w:top w:val="single" w:sz="8" w:space="0" w:color="auto"/>'
    if alt_kenar:
        kenar += '<w:bottom w:val="single" w:sz="8" w:space="0" w:color="auto"/>'
    return ('<w:tbl xmlns:w="%s"><w:tblPr><w:tblW w:w="%d" w:type="dxa"/><w:tblInd w:w="0" w:type="dxa"/>%s'
            '<w:tblLayout w:type="fixed"/><w:tblCellMar><w:left w:w="57" w:type="dxa"/><w:right w:w="57" w:type="dxa"/></w:tblCellMar>'
            '<w:tblLook w:val="04A0" w:firstRow="1" w:lastRow="0" w:firstColumn="1" w:lastColumn="0" w:noHBand="0" w:noVBand="1"/>'
            '</w:tblPr><w:tblGrid>%s</w:tblGrid>'
            % (W, sum(gen), "<w:tblBorders>%s</w:tblBorders>" % kenar if kenar else "",
               "".join('<w:gridCol w:w="%d"/>' % g for g in gen)))


def ara_paragraf_xml(rsid):
    return ('<w:p xmlns:w="%s" w:rsidR="%s" w:rsidRDefault="%s" w:rsidP="%s"><w:pPr><w:keepNext/><w:snapToGrid w:val="0"/>'
            '<w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/>'
            '<w:rPr><w:sz w:val="2"/><w:szCs w:val="2"/></w:rPr></w:pPr></w:p>' % (W, rsid, rsid, rsid))


def tablo_xml(yapi, govde, rsid):
    gen = [int(g) for g in yapi["genislikler"]]
    hiza = yapi["hiza"]
    toplam = sum(gen)
    beklenen = SAYFA_GENISLIK_YATAY if yapi.get("yatay") else SAYFA_GENISLIK
    if abs(toplam - beklenen) > 4:
        raise ValueError("Sütun genişlikleri toplamı %d, beklenen %d" % (toplam, beklenen))
    boyut = int(yapi.get("yazi_boyutu", 18))
    ust = []
    i = 0
    for u in yapi["ust_baslik"] or []:
        span = int(u["span"])
        ust.append(hucre_xml(sum(gen[i:i + span]), u["metin"], rsid, "center" if i > 0 else "left", kalin=True, span=span,
                             dikey="bottom", boyut=boyut, alt_cizgi=bool(yapi.get("ust_cizgi", True)) and bool(u["metin"]) and i > 0))
        i += span
    if ust and i != len(gen):
        raise ValueError("Üst başlık kapsamı sütun sayısına eşit değil")
    turler = yapi["satir_turleri"]
    girintiler = yapi["girintiler"]
    if len(turler) != len(govde):
        raise ValueError("Satır türü sayısı veri satırı sayısına eşit değil")
    alt = [hucre_xml(gen[j], yapi["alt_baslik"][j], rsid, hiza[j], kalin=True, alt_cizgi=True, dikey="bottom", boyut=boyut) for j in range(len(gen))]

    def govde_hucreleri(k):
        satir = govde[k]
        tur = turler[k]
        if tur == "bolum":
            return [hucre_xml(sum(gen), satir[0], rsid, "left", kalin=True, span=len(gen), boyut=boyut)]
        if tur == "kolon":
            return [hucre_xml(gen[j], satir[j], rsid, hiza[j], kalin=True, alt_cizgi=True, dikey="bottom", boyut=boyut)
                    for j in range(len(gen))]
        ind = 170 * int(girintiler[k])
        hucreler = [hucre_xml(gen[0], satir[0], rsid, "left", girinti=ind, boyut=boyut)]
        for j in range(1, len(gen)):
            hucreler.append(hucre_xml(gen[j], satir[j], rsid, hiza[j], boyut=boyut))
        return hucreler

    def ust_satirlari(yinelenir, sonrakiyle):
        satirlar = [satir_xml(ust, rsid, baslik=yinelenir, sonrakiyle=sonrakiyle)] if ust else []
        return satirlar + [satir_xml(alt, rsid, baslik=yinelenir, sonrakiyle=sonrakiyle)]

    if "kolon" not in turler:
        tbl = tablo_acilisi(gen) + "".join(ust_satirlari(True, False))
        for k in range(len(govde)):
            tbl += satir_xml(govde_hucreleri(k), rsid)
        return [tbl + "</w:tbl>"]
    tut = birlikte_tut(turler, 2 if ust else 1)
    nesneler = nesne_bolumleri(turler)
    parcalar = []
    if nesneler[0]["anahtar"][0] != "ust":
        parcalar.append(ust_satirlari(False, True))
    for x in nesneler:
        satirlar = ust_satirlari(True, True) if x["anahtar"][0] == "ust" else []
        for k in range(x["bas"], x["son"]):
            baslik = k < x["baslik_son"]
            sonrakiyle = baslik or (tut[k] and k < x["son"] - 1)
            satirlar.append(satir_xml(govde_hucreleri(k), rsid, baslik=baslik, sonrakiyle=sonrakiyle))
        parcalar.append(satirlar)
    son = len(parcalar) - 1
    return [tablo_acilisi(gen, ust_kenar=(i == 0), alt_kenar=(i == son)) + "".join(p) + "</w:tbl>"
            for i, p in enumerate(parcalar)]


def csv_oku(yol):
    import csv
    with open(yol, encoding="utf-8", newline="") as f:
        okuyucu = csv.reader(f)
        next(okuyucu)
        return [list(s) for s in okuyucu]


def kayit_ozellikleri(d):
    cp = d.core_properties
    simdi = dt.datetime.now(dt.timezone.utc).replace(second=0, microsecond=0, tzinfo=None)
    cp.author = YAZAR
    cp.last_modified_by = YAZAR
    cp.title = ""
    cp.subject = ""
    cp.keywords = ""
    cp.comments = ""
    cp.category = ""
    cp.created = simdi
    cp.modified = simdi
    cp.revision = 1


def tablo_bloku_ekle(sect, yapi, rsid, sayfa_basligi):
    govde = csv_oku(yapi_csv_yolu(yapi))
    baslik_p = p_xml([(sayfa_basligi + ".", True, None), (" " + yapi["baslik"], False, None)], STIL["baslik"], rsid, ind_sol=0)
    sect.addprevious(etree.fromstring(baslik_p))
    for i, nesne in enumerate(tablo_xml(yapi, govde, rsid)):
        if i > 0:
            sect.addprevious(etree.fromstring(ara_paragraf_xml(rsid)))
        sect.addprevious(etree.fromstring(nesne))
    for i, metin in enumerate(yapi["dipnotlar"]):
        ek = '<w:spacing w:before="60"/>' if i == 0 else ""
        sect.addprevious(etree.fromstring(p_xml([(metin, False, 16)], STIL["dipnot"], rsid, ind_sol=0, ek_ppr=ek)))


def yapi_csv_yolu(yapi):
    csv_yolu = Path(yapi["csv"])
    if not csv_yolu.is_absolute() and not csv_yolu.exists():
        csv_yolu = KOK / csv_yolu
    return csv_yolu


def bolum_ozellikleri_xml(yatay):
    if yatay:
        sayfa = '<w:pgSz w:w="16838" w:h="11906" w:orient="landscape" w:code="9"/>'
        kenar = '<w:pgMar w:top="1134" w:right="720" w:bottom="907" w:left="720" w:header="720" w:footer="612" w:gutter="0"/>'
    else:
        sayfa = '<w:pgSz w:w="11906" w:h="16838" w:code="9"/>'
        kenar = '<w:pgMar w:top="1134" w:right="720" w:bottom="907" w:left="720" w:header="720" w:footer="612" w:gutter="0"/>'
    return '<w:type w:val="nextPage"/>%s%s<w:cols w:space="425"/><w:docGrid w:type="lines" w:linePitch="326"/>' % (sayfa, kenar)


def bolum_sonu_xml(yatay, rsid):
    return ('<w:p xmlns:w="%s" w:rsidR="%s" w:rsidRDefault="%s" w:rsidP="%s"><w:pPr><w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/>'
            '<w:rPr><w:sz w:val="2"/><w:szCs w:val="2"/></w:rPr><w:sectPr w:rsidR="%s" w:rsidSect="%s">%s</w:sectPr></w:pPr></w:p>'
            % (W, rsid, rsid, rsid, rsid, rsid, bolum_ozellikleri_xml(yatay)))


def belge_uret(yapi_yolu):
    yapi_yolu = Path(yapi_yolu)
    yapi = json.loads(yapi_yolu.read_text(encoding="utf-8"))
    hedef = yapi_yolu.with_name(yapi_yolu.name.replace("_yapi.json", ".docx"))
    taban = hedef.with_name(hedef.stem + "_taban.docx")
    sablondan_taban(taban)
    d = docx.Document(str(taban))
    rsid = kayitli_rsid(d)
    sect = d.element.body.find(q("sectPr"))
    tablo_bloku_ekle(sect, yapi, rsid, "Table %s" % (re.sub(r"\D", "", yapi["sayfa"]) or "1"))
    kayit_ozellikleri(d)
    d.save(str(hedef))
    taban.unlink()
    return hedef


def birlesik_uret(hedef, yapi_yollari):
    hedef = Path(hedef)
    taban = hedef.with_name(hedef.stem + "_taban.docx")
    sablondan_taban(taban)
    d = docx.Document(str(taban))
    rsid = kayitli_rsid(d)
    govde_el = d.element.body
    sect = govde_el.find(q("sectPr"))
    son_yatay = False
    for k, y in enumerate(yapi_yollari):
        yapi = json.loads(Path(y).read_text(encoding="utf-8"))
        yatay = bool(yapi.get("yatay"))
        if k > 0:
            sect.addprevious(etree.fromstring(bolum_sonu_xml(son_yatay, rsid)))
        tablo_bloku_ekle(sect, yapi, rsid, yapi["sayfa"])
        son_yatay = yatay
    for c in list(sect):
        sect.remove(c)
    for e in etree.fromstring('<w:sectPr xmlns:w="%s">%s</w:sectPr>' % (W, bolum_ozellikleri_xml(son_yatay))):
        sect.append(e)
    kayit_ozellikleri(d)
    d.save(str(hedef))
    taban.unlink()
    return hedef


def main(argv):
    if not argv:
        print("Kullanım: python tablo_docx.py <Tablo_yapi.json> [...] | --birlesik <hedef.docx> <yapi.json> [...]")
        return 1
    if argv[0] == "--birlesik":
        h = birlesik_uret(argv[1], argv[2:])
        print("Üretildi: %s (%d tablo)" % (h, len(argv) - 2))
        return 0
    for y in argv:
        h = belge_uret(y)
        print("Üretildi: %s" % h)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
