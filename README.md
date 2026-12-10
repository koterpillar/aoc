# Advent of Code

## Credentials

Log in to [AOC](https://adventofcode.com/), open browser inspector, Storage,
Cookies and copy the _value_ of `session` cookie to `.session-cookie`.

## Running

Requires [watchexec](https://github.com/watchexec/watchexec#install).

```shell
./run

# specific year, last day
./run 2017

# specific year and day
./run 2017 05

# See main/Main.hs for more
```

## New day

```shell
./create_day

# specific year, next day
./create_day 2020

# specific year and day
./create_day 2020 6
```

## Formatting

Install the latest [Fourmolu release](https://github.com/fourmolu/fourmolu/releases/latest)
to match CI.

```shell
./format                # Format unstaged changes
./format --cached       # Format working copies of files with staged changes
./format --all          # Format all tracked and non-ignored files
./format --all --check  # Check formatting without editing files
```
