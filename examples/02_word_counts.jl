# Count the words in a text, find the most common ones, and turn counts into frequencies.

using DictTools
using Dictionaries: Dictionary

text = """
The quick brown fox jumps over the lazy dog. The dog sleeps, and the fox runs.
A fox is quick; a dog is lazy. Foxes and dogs are not friends, but the foxes
and the dogs share the field. The field is green, and the fox likes the field.
"""

words = split(lowercase(text), r"[^a-z]+"; keepempty=false)

# `count_map` returns a `Dictionary` by default. Keys are in order of first appearance.
counts = count_map(words)
println(length(words), " words, ", length(counts), " distinct")

# The `n` most common keys. `pairs` iterates `k => v` for any kind of dictionary.
top(d, n) = first(sort!(collect(pairs(d)); by=last, rev=true), n)
println("most common: ", top(counts, 5))

# Ignore short words. `filterkeys` passes the key to the predicate, whatever the kind of dictionary.
long_words = filterkeys(w -> length(w) > 3, counts)
println("most common long words: ", top(long_words, 3))

# Count only some words, with the filter argument of `count_map`.
animals = count_map(words, in(("fox", "foxes", "dog", "dogs")))
println("animals: ", animals)

# Combine singular and plural with `map_keys`. Counts for keys with the same image are added.
singular(w) = endswith(w, "es") ? w[1:end-2] : endswith(w, "s") ? w[1:end-1] : w
println("animals, singular: ", map_keys(animals, singular))

# Frequencies: values divided by their sum.
freq = normalize(map_keys(animals, singular))
println("frequencies: ", freq)

# Add counts from more text to the same counter. The keys are `SubString`s, and new keys are converted.
add_counts!(counts, split("the fox and the hen"))
add_count!(counts, "hen", 10)
println("after more text: fox => ", counts["fox"], ", hen => ", counts["hen"])

# The same code works with a `Dict`. Only the first argument of `count_map` changes.
counts_dict = count_map(Dict, words)
println("Dict has the same counts as the Dictionary (before adding text): ",
        dictequal(counts_dict, count_map(words)))

# Words that appear exactly once.
println("hapax legomena: ", sort!(collect(keys(filtervalues(==(1), counts_dict)))))
