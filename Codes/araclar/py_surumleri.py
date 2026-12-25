import sys
from importlib import metadata


def main():
    for ad in sys.argv[1:]:
        print("%s %s" % (ad, metadata.version(ad.lower())))


if __name__ == "__main__":
    main()
