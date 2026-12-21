"""Summarise a pull request's reviews for a status line.

Input: the JSON array (one page) `gh api repos/<o>/<r>/pulls/<n>/reviews` prints.
"""

import json
import os
import sys


def reviewer_logins(reviews: list[dict]) -> list[str]:
    return [r["user"]["login"] for r in reviews]


def page_limit() -> int:
    return int(os.environ.get("REVIEW_PAGE_LIMIT", "100"))


def main() -> None:
    reviews = json.load(sys.stdin)[: page_limit()]
    if not reviews:
        print("no reviews")
        return
    logins = reviewer_logins(reviews)
    print(f"{logins[-1]} and {len(set(logins)) - 1} others")


if __name__ == "__main__":
    main()
