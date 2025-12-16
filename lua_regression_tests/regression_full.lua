-- Regression test: full feature set
local count = 0

function makeCounter()
    local n = 0
    return function()
        n = n + 1
        return n
    end
end

obj = {value = 100}

function obj:increment(x)
    self.value = self.value + x
    return self.value
end

counter = makeCounter()
a = counter()
b = counter()

obj:increment(10)

for i = 1, 3 do
    count = count + 1
end

do
    local temp = 5
    result = temp * 2
end