import argparse
import json
from pathlib import Path

from aocd.models import Puzzle, User


ROOT = Path(__file__).resolve().parents[1]
DAYS = ROOT / "AdventOfCode" / "Days"
SESSION = ROOT / ".session"


def fetch_input(puzzle: Puzzle, directory: Path) -> None:
    destination = directory / "input.txt"

    if destination.exists() and destination.stat().st_size:
        print("Input already exists.")
        return

    destination.write_text(puzzle.input_data, encoding="utf-8")
    print("Downloaded input.")


def fetch_examples(puzzle: Puzzle, directory: Path) -> None:
    destination = directory / "examples"
    destination.mkdir(parents=True, exist_ok=True)

    answers = {}

    for index, example in enumerate(puzzle.examples, start=1):
        filename = f"{index:02d}.txt"

        (destination / filename).write_text(
            example.input_data,
            encoding="utf-8",
        )

        answers[filename] = {
            "part1": example.answer_a,
            "part2": example.answer_b,
        }

    (destination / "answers.json").write_text(
        json.dumps(answers, indent=2) + "\n",
        encoding="utf-8",
    )

    print(f"Downloaded {len(answers)} examples.")


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("year", type=int)
    parser.add_argument("day", type=int)
    parser.add_argument(
        "target",
        choices=["input", "examples", "all"],
        default="all",
        nargs="?",
    )

    args = parser.parse_args()

    directory = DAYS / f"{args.day:02d}"
    directory.mkdir(parents=True, exist_ok=True)

    user = User(token=SESSION.read_text().strip())
    puzzle = Puzzle(year=args.year, day=args.day, user=user)

    if args.target in ("input", "all"):
        fetch_input(puzzle, directory)

    if args.target in ("examples", "all"):
        fetch_examples(puzzle, directory)


if __name__ == "__main__":
    main()
