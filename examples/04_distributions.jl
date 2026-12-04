# Probability distributions as dictionaries: from samples to frequencies,
# marginal distributions, and conditional distributions.

using DictTools
using Dictionaries: Dictionary
using Random: Xoshiro
using ZChop: nchop  # Loading ZChop loads methods of `nchop` and `zchop` for `Dictionary`

rng = Xoshiro(42)

#### Two dice

# Exact joint distribution of two fair dice. Keys are (first, second).
outcomes = [(a, b) for a in 1:6 for b in 1:6]
joint = normalize(count_map(outcomes))

# Marginal distribution of the sum. `map_keys` adds the probabilities of keys with the same sum.
sum_dist = map_keys(joint, sum)
println("P(sum = 7) = ", sum_dist[7], "  (exact: ", 6 / 36, ")")

# Marginal distribution of the first die.
first_die = map_keys(joint, first)
println("P(first = 3) = ", first_die[3])

# Conditional distribution of the sum, given that the first die is 6: filter, then normalize.
given_six = normalize(map_keys(filterkeys(k -> k[1] == 6, joint), sum))
println("P(sum | first = 6) = ", given_six)
# Round away floating point noise in the values. The keys are not changed.
println("P(sum | first = 6) = ", nchop(given_six; digits=12))

# The same, estimated from samples. `count_map` accepts any iterable, here a generator.
nsamples = 100_000
samples = ((rand(rng, 1:6), rand(rng, 1:6)) for _ in 1:nsamples)
estimate = map_keys(normalize(count_map(samples)), sum)
maxerr = maximum(abs(estimate[k] - sum_dist[k]) for k in keys(sum_dist))
println("largest error of sampled sum distribution: ", round(maxerr; digits=4))

#### Measurement counts of bitstrings

# Counts of measured bitstrings, for example from a quantum computer. Qubit 1 is the leftmost character.
counts = Dictionary(["000", "011", "101", "110", "111"], [480, 22, 19, 461, 18])

# The probability distribution of each single qubit, and of the pair (qubit 2, qubit 3).
probs = normalize(counts)
for q in 1:3
    println("qubit $q: ", map_keys(probs, s -> s[q]))
end
println("qubits 2,3: ", map_keys(probs, s -> s[2:3]))

# Parity of the bitstrings, and the expectation value of Z⊗Z⊗Z.
parity(s) = isodd(count(==('1'), s)) ? -1 : 1
by_parity = map_keys(probs, parity)
println("P(parity) = ", by_parity, ",  <ZZZ> = ", sum(k * p for (k, p) in pairs(by_parity)))

# Drop rare outcomes (probability < 0.05) and renormalize.
println("without rare outcomes: ", normalize(filtervalues(>=(0.05), probs)))

# Total variation distance between two distributions with possibly different keys.
function tv_distance(p, q)
    ks = union(keys(p), keys(q))
    return sum(abs(get(p, k, 0.0) - get(q, k, 0.0)) for k in ks) / 2
end
ideal = Dictionary(["000", "110"], [0.5, 0.5])
println("TV distance from ideal: ", tv_distance(probs, ideal))
println("TV distance (Dict version of ideal): ", tv_distance(probs, construct(Dict, ideal)))
