set shell := ["bash", "-eu", "-c"]

year := "2026"
days := "AdventOfCode/Days"
template := "templates/Day.lean"
fetcher := "scripts/fetch.py"

default:
    @just --list

day action n *args:
    @just --set year "{{year}}" day-{{action}} {{n}} {{args}}

[private]
day-new n:
    @mkdir -p "{{days}}/{{n}}"
    @test -f "{{days}}/{{n}}/Main.lean" || cp "{{template}}" "{{days}}/{{n}}/Main.lean"
    @python "{{fetcher}}" {{year}} {{n}} all

[private]
day-fetch n:
    @python "{{fetcher}}" {{year}} {{n}} input

[private]
day-examples n:
    @python "{{fetcher}}" {{year}} {{n}} examples

[private]
day-run n input="input.txt":
    @cd "{{days}}/{{n}}" && lake env lean --run Main.lean "{{input}}"

[private]
day-julia n input="input.txt":
    @cd "{{days}}/{{n}}" && julia --project="{{justfile_directory()}}" main.jl "{{input}}"

[private]
day-check n:
    @cd "{{days}}/{{n}}" && lake env lean Main.lean

[private]
day-bench n:
    @cd "{{days}}/{{n}}" && hyperfine 'lake env lean --run Main.lean'

learn file:
    @lake env lean "AdventOfCode/LearnLean/{{file}}.lean"
