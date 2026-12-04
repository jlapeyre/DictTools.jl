# Track stock in a shop: receive and sell items, merge shipments, and price the stock.
#
# The functions take the dictionary type as an argument, to show that the same code works for each.

using DictTools
using Dictionaries: Dictionary
using OrderedCollections: OrderedDict

function run_shop(T)
    stock = T{String, Int}()
    price = construct(T, ["apple", "pear", "plum", "fig"], [0.50, 0.75, 0.40, 1.20])

    # Receive a delivery: a list of items, one entry per unit.
    add_counts!(stock, ["apple", "apple", "pear", "plum", "plum", "plum"])
    # Receive a delivery: item and quantity.
    for (item, n) in [("fig", 4), ("apple", 10)]
        add_count!(stock, item, n)
    end

    # Sell items. Selling is adding a negative count. We must not sell what we do not have.
    refused = Tuple{String, Int}[]
    for (item, n) in [("plum", 3), ("fig", 5), ("apple", 2)]
        if get(stock, item, 0) >= n
            add_count!(stock, item, -n)
        else
            push!(refused, (item, n))
        end
    end

    # Remove items that are sold out. There is no in-place filter that works for both kinds,
    # so find the keys first, then delete them.
    for item in collect(keys(filtervalues(==(0), stock)))
        deletekey!(stock, item)
    end

    # Merge a shipment from another store. `combine_values!` adds to existing counts, or inserts.
    shipment = construct(T, ["pear", "kiwi"], [5, 7])
    for (item, n) in pairs(shipment)
        combine_values!(stock, +, item, n)
    end

    # A new item gets a price.
    setvalue!(price, "kiwi", 0.30)

    # A sale: every price is reduced by 20%. `mapvalues` returns the same kind of dictionary.
    sale_price = mapvalues(p -> round(0.8p; digits=2), price)

    # The value of the stock, and the items whose stock is worth more than 2.
    value = Dict(item => n * sale_price[item] for (item, n) in pairs(stock))
    worth = filterkeys(item -> value[item] > 2, stock)

    # Discontinue an item: remove it and report how many were left.
    left = popkey!(stock, "pear", 0)

    return (; stock, refused, sale_price, total=sum(values(value)), worth, left)
end

for T in (Dict, OrderedDict, Dictionary)
    r = run_shop(T)
    println("==== ", T)
    println("refused:    ", r.refused)
    println("stock:      ", r.stock)
    println("sale price: ", r.sale_price)
    println("total:      ", r.total)
    println("worth > 2:  ", r.worth)
    println("discontinued pears: ", r.left)
end

# The results are the same for each kind of dictionary.
println("\nsame stock for Dict and Dictionary: ", dictequal(run_shop(Dict).stock, run_shop(Dictionary).stock))
