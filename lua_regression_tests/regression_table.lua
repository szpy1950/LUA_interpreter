-- Regression test: tables
person = {
    name = "Alice",
    age = 30
}

numbers = {10, 20, 30, 40}

mixed = {
    1, 2, 3,
    key = "value",
    ["computed"] = 42
}

person.city = "Paris"
numbers[5] = 50