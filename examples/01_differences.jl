# A tour of the places where `Dict` and `Dictionary` behave differently,
# and the DictTools function that behaves the same way for both.
#
# Each line runs the same code on a `Dict` and on a `Dictionary`, and prints
# the result, or the error.

using DictTools
using Dictionaries: Dictionary

d = Dict("a" => 1, "b" => 2, "c" => 3)
D = Dictionary(["a", "b", "c"], [1, 2, 3])

# Run `f` on both, and print the result or the error, side by side.
function both(desc, f)
    show1(x) = try
        r = f(x)
        s = repr(r; context=:compact => true)
        length(s) > 34 ? s[1:32] * "…" : s
    catch e
        "ERROR: " * string(nameof(typeof(e)))
    end
    println(rpad(desc, 34), rpad(show1(copy(d)), 38), show1(copy(D)))
end

println(rpad("", 34), rpad("Dict", 38), "Dictionary")
println("-"^110)

println("# Iteration gives pairs for Dict, values for Dictionary")
both("first(d)", first)
both("collect(d)", collect)
both("sum(d)", sum)
both("2 in d", x -> 2 in x)
both("first(pairs(d))  [portable]", x -> first(pairs(x)))
both("sum(values(d))   [portable]", x -> sum(values(x)))

println("\n# Adding a new key")
both("d[\"z\"] = 26", x -> (x["z"] = 26; x["z"]))
both("insert!(d, \"z\", 26)", x -> (insert!(x, "z", 26); x["z"]))
both("setvalue!(d, \"z\", 26)", x -> setvalue!(x, "z", 26)["z"])
both("insertnew!(d, \"a\", 0)", x -> insertnew!(x, "a", 0))

println("\n# Removing keys")
both("delete!(d, \"zz\")", x -> length(delete!(x, "zz")))
both("deletekey!(d, \"zz\")", x -> length(deletekey!(x, "zz")))
both("pop!(d, \"a\")", x -> pop!(x, "a"))
both("popkey!(d, \"a\")", x -> popkey!(x, "a"))
both("popkey!(d, \"zz\", 0)", x -> popkey!(x, "zz", 0))

println("\n# Transforming")
both("map(v -> 10v, d)", x -> map(v -> 10v, x))
both("mapvalues(v -> 10v, d)", x -> mapvalues(v -> 10v, x))
both("filter(isodd, d)", x -> filter(isodd, x))
both("filtervalues(isodd, d)", x -> filtervalues(isodd, x))
both("filterkeys(!=(\"b\"), d)", x -> filterkeys(!=("b"), x))

println("\n# Equality: key order matters for Dictionary")
both("d == reversed d", x -> x == construct(typeof(x), reverse(collect(keys(x))), reverse(collect(values(x)))))
both("dictequal(d, reversed d)", x -> dictequal(x, construct(typeof(x), reverse(collect(keys(x))), reverse(collect(values(x))))))
println("d == D: ", d == D, "    dictequal(d, D): ", dictequal(d, D))

println("\n# Constructing and converting")
println("construct(Dict, ks, vs)        ", construct(Dict, ["x", "y"], [1, 2]))
println("construct(Dictionary, ks, vs)  ", construct(Dictionary, ["x", "y"], [1, 2]))
both("Dict(d)", Dict)
both("construct(Dict, d)", x -> construct(Dict, x))
both("Dictionary(d)", Dictionary)
