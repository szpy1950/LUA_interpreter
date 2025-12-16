-- Regression test: functions
function add(a, b)
    return a + b
end

function factorial(n)
    if n <= 1 then
        return 1
    else
        return n * factorial(n - 1)
    end
end

result = add(3, 4)
fact5 = factorial(5)