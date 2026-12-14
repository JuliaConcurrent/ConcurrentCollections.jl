module Utils

function maptasks(f, xs)
    tasks = Task[]
    for x in xs
        t = Threads.@spawn f(x)
        push!(tasks, t)
    end
    return tasks
end

end  # module
