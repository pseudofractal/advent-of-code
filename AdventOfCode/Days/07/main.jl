using JuMP, HiGHS

function solve_puzzle(filename)
    model = Model(HiGHS.Optimizer)
    set_silent(model)

    xs = Dict{String, VariableRef}()
    ys = Dict{String, VariableRef}()
    coord(name) = (
        get!(() -> @variable(model), xs, name),
        get!(() -> @variable(model), ys, name),
    )

    for line in eachline(filename)
        parts = split(line)
        isempty(parts) && continue

        if parts[2:3] == ["is", "at"]
            tx, ty = coord(parts[1])
            px, py = parse.(Int, split(parts[4], ","))
            @constraint(model, tx == px)
            @constraint(model, ty == py)
        elseif parts[4] == "from"
            tx, ty = coord(parts[1])
            bx, by = coord(parts[5])
            dx, dy = parse.(Int, split(parts[3], ","))
            @constraint(model, tx - bx == dx)
            @constraint(model, ty - by == dy)
        elseif parts[2:3] == ["is", "between"]
            tx, ty = coord(parts[1])
            lx, ly = coord(parts[4])
            rx, ry = coord(parts[6])
            @constraint(model, 2tx == lx + rx)
            @constraint(model, 2ty == ly + ry)
        end
    end

    optimize!(model)
    println("Part 1: $(round(Int, value(xs["SHOVEL"]))),$(round(Int, value(ys["SHOVEL"])))")
    return println("Part 2: $(round(Int, value(xs["X"]))),$(round(Int, value(ys["X"])))")
end

solve_puzzle("input.txt")
