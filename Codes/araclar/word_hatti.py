import os
import re
import subprocess
import sys
import time
import zipfile
from pathlib import Path

ARACLAR = Path(__file__).resolve().parent
PYTHON = sys.executable
KAYIT_BETIGI = ARACLAR / "word_kaydet_kapat.applescript"
WORD_ADI = "Microsoft Word"


def calistir(argumanlar, ad):
    sonuc = subprocess.run(argumanlar, capture_output=True, text=True)
    cikti = (sonuc.stdout + sonuc.stderr).strip()
    print("  [%s] çıkış kodu %d" % (ad, sonuc.returncode))
    for satir in cikti.splitlines():
        print("    " + satir)
    return sonuc.returncode, cikti


def word_calisiyor():
    return subprocess.run(["pgrep", "-x", WORD_ADI], capture_output=True).returncode == 0


def acik_belge_sayisi():
    s = subprocess.run(["osascript", "-e", 'tell application "Microsoft Word" to count documents'],
                       capture_output=True, text=True)
    try:
        return int(s.stdout.strip())
    except ValueError:
        return -1


def word_kaydi_yapildi(docx):
    try:
        with zipfile.ZipFile(docx) as z:
            govde = z.read("word/document.xml").decode("utf-8")
    except (zipfile.BadZipFile, KeyError):
        return False
    paragraflar = re.findall(r"<w:p[ >]", govde)
    return bool(paragraflar) and len(re.findall(r'w14:paraId="', govde)) >= len(paragraflar)


def word_ile_kaydet(docx, deneme_sayisi=4):
    onceden_calisiyordu = word_calisiyor()
    for deneme in range(1, deneme_sayisi + 1):
        kod, cikti = calistir(["open", "-g", "-a", WORD_ADI, docx], "word açılış (deneme %d)" % deneme)
        if kod == 0:
            kod, cikti = calistir(["osascript", str(KAYIT_BETIGI), docx, "150"], "word kayıt (deneme %d)" % deneme)
        if kod == 0 and word_kaydi_yapildi(docx):
            break
        print("  Word kaydı belgeye yansımadı; yeniden deneniyor")
        time.sleep(3)
    else:
        return False
    if not onceden_calisiyordu and acik_belge_sayisi() == 0:
        calistir(["osascript", "-e", 'tell application "Microsoft Word" to quit'], "word kapat")
    return True


def belge_isle(docx):
    docx = str(Path(docx).resolve())
    print("=== %s" % docx)
    adimlar = [
        ("python izi temizle (1)", [PYTHON, str(ARACLAR / "docx_python_izi_temizle.py"), docx]),
    ]
    for ad, arg in adimlar:
        kod, _ = calistir(arg, ad)
        if kod != 0:
            return False
    if not word_ile_kaydet(docx):
        return False
    for ad, arg in [
        ("python izi temizle (2)", [PYTHON, str(ARACLAR / "docx_python_izi_temizle.py"), docx]),
        ("eklenti ve ozel ozellik izi temizle", [PYTHON, str(ARACLAR / "docx_ek_izi_temizle.py"), docx]),
    ]:
        kod, _ = calistir(arg, ad)
        if kod != 0:
            return False
    kod, cikti = calistir([PYTHON, str(ARACLAR / "word_dogal.py"), "--sadece-denetle", docx], "denetim")
    hata = [s for s in cikti.splitlines() if "[HATA]" in s]
    print("  HATA sayısı: %d" % len(hata))
    return kod == 0 and not hata


def main(argv):
    if not argv:
        print("Kullanım: python word_hatti.py <belge.docx> [...]")
        return 1
    baslangic = time.time()
    tamam = True
    for d in argv:
        if not os.path.exists(d):
            print("Dosya yok: %s" % d)
            tamam = False
            continue
        tamam = belge_isle(d) and tamam
    print("Süre: %.1f sn; sonuç: %s" % (time.time() - baslangic, "HATA sıfır" if tamam else "HATA var"))
    return 0 if tamam else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
