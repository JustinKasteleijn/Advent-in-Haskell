# Advent-in-Haskell

## Usage

Run an Advent of Code solution by specifying the year and day:

```bash
cabal run aoc -- 2015 2
```

By default, both parts are executed.

To run a specific part, use `--part` or its shorthand `-p`:

```bash
cabal run aoc -- 2015 2 --part 1
cabal run aoc -- 2015 2 -p 2
```

- `--part 1` runs part 1.
- `--part 2` runs part 2.
- Omitting `--part` runs both parts.

## Tests

Run the example tests for a specific day using `--test`:

```bash
cabal run aoc -- 2015 2 --test
```

By default, tests for both parts are executed.

You can also use `--part` (or `-p`) to run tests for a specific part:

```bash
cabal run aoc -- 2015 2 --test --part 1
cabal run aoc -- 2015 2 --test -p 2
```

- `--test` runs the example tests instead of the puzzle solutions.
- `--test -p 1` runs only the part 1 tests.
- `--test -p 2` runs only the part 2 tests.
- Omitting `--part` runs tests for both parts.
