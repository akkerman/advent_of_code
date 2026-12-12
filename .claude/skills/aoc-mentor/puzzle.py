"""Print de puzzelbeschrijving van een AoC-dag (alleen de <article>-blokken).

Draai vanuit de aoc-map met PYTHONPATH op die map, zodat aoc.py en .cookie gevonden worden.
"""
import html
import re
import sys

import requests

from aoc import getenv


def main(year: int, day: int) -> None:
    response = requests.get(
        f"https://adventofcode.com/{year}/day/{day}",
        headers={"cookie": getenv("cookie")},
        timeout=20,
    )
    response.raise_for_status()
    articles = re.findall(r"<article[^>]*>(.*?)</article>", response.text, re.DOTALL)
    if not articles:
        sys.exit("Geen puzzelbeschrijving gevonden.")
    for article in articles:
        print(html.unescape(re.sub(r"<[^>]+>", "", article)).strip(), end="\n\n")


if __name__ == "__main__":
    main(int(sys.argv[1]), int(sys.argv[2]))
