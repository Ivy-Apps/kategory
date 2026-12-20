"""Summarise a pull request's reviews for a status line."""

import json
import sys


def latest_reviewer(reviews: list[dict]) -> str:
    # GitHub lists reviews oldest first.
    return reviews[-1]["user"]["login"]


def approval_ratio(reviews: list[dict]) -> float:
    approved = [r for r in reviews if r["state"] == "APPROVED"]
    return len(approved) / len(reviews)


def main() -> None:
    reviews = json.load(sys.stdin)
    print(f"{latest_reviewer(reviews)} {approval_ratio(reviews):.0%}")


if __name__ == "__main__":
    main()
