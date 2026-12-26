return {
	-- only = "5.1" skips it on newer Lua since those changed the rule
	same = {
		{ "truthiness", [=[
			show(0 and "zero is true")
			show("" and "empty is true")
			show(nil or "nil is false")
			show(false or nil)
			show(nil and 1)
			show(false and 1)
			show(not 0)
			show(not nil)
			local t = {}
			show(t.missing or 0)
			show(t.missing == nil)
			if t.missing then show("wrong") elseif 0 then show("right") end
			local n = 0
			while n < 3 and (n or false) do n = n + 1 end
			show(n)
		]=] },
		{ "several results", [=[
			local function two() return "a", "b" end
			local function none() end
			local function tail() return two() end
			local function one() return (two()) end
			local a, b, c = two()
			show(a) show(b) show(c)
			local d, e = (two())
			show(d) show(e)
			local f, g, h = two(), two()
			show(f) show(g) show(h)
			show(#{ two() }) show(#{ (two()) }) show(#{ two(), two() }) show(#{ none() })
			show(#{ tail() }) show(#{ one() })
			local i, j = none()
			show(i) show(j)
			i, j = tail()
			show(i) show(j)
			i, j = j, i
			show(i) show(j)
			local function pass(x, y, z) show(x) show(y) show(z) end
			pass(two()) pass(two(), "c") pass((two())) pass("z", two()) pass(tail())
			local held = {}
			held.x, held.y = two()
			show(held.x) show(held.y)
		]=] },
		{ "locals", [=[
			local x = 1
			local x = x + 1
			show(x)
			do local x = x + 1 show(x) end
			show(x)
			local class, new, delete, this, let, eval, arguments = 1, 2, 3, 4, 5, 6, 7
			show(class + new + delete + this + let + eval + arguments)
			local first, number, results, Table, undefined = 1, 2, 3, 4, 5
			show(first + number + results + Table + undefined)
			local _, _ = 1, 2
			show(_)
		]=] },
		{ "closures", [=[
			local fs = {}
			for i = 1, 3 do local j = i * 10 table.insert(fs, function() j = j + 1 return i + j end) end
			for _, f in ipairs(fs) do show(f()) show(f()) end
			local function counter()
				local n = 0
				return function() n = n + 1 if n < 4 then return n end return nil end
			end
			for n in counter() do show(n) end
			local fact
			fact = function(n) if n < 2 then return 1 end return n * fact(n - 1) end
			show(fact(10))
		]=] },
		{ "loops", [=[
			for i = 3, 1, -1 do show(i) end
			for i = 1, 0 do show("never") end
			for i = 1, 2, 0.5 do show(i * 2) end
			for i = 1, 5 do if i == 3 then break end show(i) end
			local n = 0
			while true do n = n + 1 if n > 3 then break end end
			show(n)
			for _, v in ipairs({ 1, 2, nil, 4 }) do show(v) end
		]=] },
		{ "tables", [=[
			local t = {}
			for i = 1, 5 do t[i] = i end
			show(#t)
			t[5] = nil show(#t)
			t[#t + 1] = "x" show(#t) show(t[5])
			t[7] = "gap" t[6] = "fill" show(#t)
			show(t[1.5]) show(t[0]) show(t[-1])
			t[0] = "zero" t[1.5] = "half" t["1"] = "text"
			show(t[0]) show(t[1.5]) show(t["1"]) show(t[1])
			show(table.remove(t)) show(#t)
			show(table.remove({}))
			show(table.concat({ 1, "b", 3 }, "-")) show(table.concat({}, "-"))
			show(table.concat({ 1, 2, 3, 4 }, ",", 2, 3)) show(table.concat({ 1, 2 }, ",", 3))
			local a, b = {}, {}
			show(a == b) show(a == a)
			t[a] = "by table" show(t[a]) show(t[b])
			t[true] = "yes" show(t[true]) show(t[false])
			local nested = { list = { 1, 2 }, map = { k = { "deep" } }, [10] = "ten" }
			show(nested.map.k[1]) show(nested[10]) show(#nested.list)
		]=] },
		{ "pairs", [=[
			local t = { 1, 2, 3 }
			t.a = 4 t.b = 5 t.c = nil
			local sum, count = 0, 0
			for _, v in pairs(t) do sum = sum + v count = count + 1 end
			show(sum) show(count)
			for k in pairs(t) do t[k] = nil end
			show(next(t)) show(#t)
			t.a = 1
			local k, v = next(t)
			show(k) show(v) show(next(t, "a"))
		]=] },
		{ "sort", [=[
			local t = { "b", "a", "C", "aa", "\195\169", "z", "" }
			table.sort(t)
			show(table.concat(t, ","))
			table.sort(t, function(a, b) return #a > #b or (#a == #b and a < b) end)
			show(table.concat(t, ","))
			local n = { 3, 1, 2, 10, -1 }
			table.sort(n)
			show(table.concat(n, ","))
			table.sort(n, function(a, b) return a > b end)
			show(table.concat(n, ","))
		]=] },
		{ "arithmetic", [=[
			local zero = 0
			show("10" + 5) show("3" * "4") show("0x10" + 0) show(" 7 " - 1) show(-"2")
			show(1 .. "x" .. 2) show("10" == 10) show("a" < "b") show("Z" < "a") show("" < "a") show("10" < "9")
			show(5 % 3) show(-5 % 3) show(5 % -3) show(-5 % -3) show(5.5 % 2) show(-0.5 % 1)
			show(2 ^ 10) show(2 ^ 0.5) show(2 ^ (-1)) show(-2 ^ 2) show(2 ^ 3 ^ 2) show(1 ^ (0 / zero)) show((-1) ^ (1 / zero))
			show(7 / 2) show(1 / zero) show(-1 / zero) show(0 / zero) show(0 / zero == 0 / zero)
			show(1 - -1) show(- -1) show(- - -1)
			show(math.floor(-1.5)) show(math.ceil(1.2)) show(math.abs(-3)) show(math.max(1, 3)) show(math.min(2, 1, 3))
			show(math.fmod(-5, 3)) show(math.sqrt(16)) show(math.huge) show(-math.huge)
		]=] },
		{ "tostring", [=[
			show(1e14) show(1e15) show(123456789012345) show(1e100) show(-1e-7) show(0.0001) show(0.00001) show(1e-5 * 1.5)
			show(0.1) show(0.1 + 0.2) show(1 / 3) show(100000000000005) show(100000000000015) show(2 ^ (-21)) show(3 * 2 ^ (-21))
			show(2 ^ 53) show(2 ^ 63) show(99999999999999.5) show(999999999999995) local zero = 0 show(zero * -1.0)
			show(true) show(nil) show("text")
		]=] },
		{ "format", [=[
			local zero = 0
			local function f(n) show(string.format("%.2f", n)) show(("%.3f"):format(n)) show(("%.0f"):format(n)) show(("%.14g"):format(n)) end
			f(0.125) f(0.375) f(-0.125) f(0.005) f(1.005) f(2.5) f(3.5) f(0.5) f(1e21) f(-1e22) f(123456789.125) f(0) f(zero * -1.0)
			f(-0.001) f(0.0625) f(0.1875) f(1 / zero) f(-1 / zero) f(0 / zero) f(999.995) f(1e300) f("0.125")
		]=] },
		{ "tonumber", [=[
			local odd = { "", " ", "1", " 1 ", "1 2", "1,000", "1.", ".5", ".", "-", "+1", "-1", "- 1", "--1", "1e5", "1E+5", "1e", "1e-2",
				"e5", "0x10", "-0x10", "0x", "0xg", "1_000", "5%", "0b1", "0o7", "\t1\n", "1\194\160", "\194\1601", "00012", "1..2", "a1" }
			for _, s in ipairs(odd) do show(tonumber(s)) end
			show(tonumber(5)) show(tonumber(nil)) show(tonumber({})) show(tonumber(true))
		]=] },
		{ "tonumber of strtod", [=[
			local odd = { "inf", "-inf", "Infinity", "INF", "nan", "infinit", "0x1p4", "0x.8", "0xA.8p1", "0x1P-2", "0x1p" }
			for _, s in ipairs(odd) do show(tonumber(s)) end
		]=], only = "5.1" },
		{ "string slices", [=[
			local s = "hello"
			show(s:sub(2)) show(s:sub(2, 3)) show(s:sub(-3)) show(s:sub(-3, -2)) show(s:sub(0)) show(s:sub(4, 2)) show(s:sub(-100, 2))
			show(s:sub(10)) show(s:sub(1, 0)) show(s:sub(2, 100)) show(s:sub(3, -10)) show((""):sub(1, 1))
			show(s:byte()) show(s:byte(-1)) show(s:byte(0)) show(s:byte(6)) show((""):byte(-1)) show(s:byte(-9))
			local a, b, c = s:byte(4, 9) show(a) show(b) show(c)
			a, b = s:byte(0, 1) show(a) show(b)
			show(s:upper()) show(("HeLLo"):lower()) show(#s)
		]=] },
		{ "bytes", [=[
			local s = "\195\137t\195\169 \240\159\152\128 \195\128"
			show(#s) show(s:lower()) show(s:upper()) show(s:byte(1)) show(s:sub(1, 2)) show(s:find("t")) show(s:gsub("[^%w%s]", "?"))
			show(s:match("%a+")) show(s:gsub("%s+", "_")) show(("a\194\160b"):find("%s")) show(s < "z") show("\239\191\189" < "\240\159\152\128")
		]=] },
		{ "find", [=[
			local s = "a.b.c"
			local a, b, c = s:find(".", 1, true) show(a) show(b) show(c)
			show((s:find("."))) show(s:find(".", 3, true)) show(s:find("x", 1, true)) show((s:find("", 1, true))) show((s:find("%.", -2)))
			a, b, c = s:find("(%a)%.(%a)", 2) show(a) show(b) show(c)
			a, b = s:find("^%s*", 3) show(a) show(b)
			show(s:find("^b")) show((s:find("^b", 3))) show((s:find("c$"))) show(s:find("a$"))
		]=] },
		{ "find past the end", [=[
			show((("abc"):find("", 10))) show((("abc"):find("", 10, true))) show((("abc"):find("^", 10)))
		]=], only = "5.1" },
		{ "match", [=[
			show(("key = value"):match("^(%w+)%s*=%s*(%w+)$")) show(("  x "):match("^%s*(.-)%s*$") .. "|")
			show(("[[a]]"):match("%[%[([^%[%]]+)%]%]")) show(("a-b"):match("[%w-]+")) show(("a]b"):match("[]]")) show(("a^b"):match("[b^]"))
			show(("x"):match("y")) show((""):match(".-")) show(("aXb"):match("%u")) show(("a\nb"):match("a.b"))
			show(("$1"):match("$%d")) show(("a$"):match("a$$")) show(("a*b"):match("(a)*")) show(("1-2"):match("%d%-%d"))
			show(("ab12"):match("()%d")) show(("ab12"):match("%a()%d()"))
			show(("%"):match("%%")) show(("\\d"):match("\\d")) show(("a|b"):match("a|b")) show(("ab"):match("a|b")) show(("a{2}"):match("a{2}"))
		]=] },
		{ "gmatch", [=[
			for k, v in ("a=1, b=2"):gmatch("(%w+)=(%w+)") do show(k) show(v) end
			for w in ("one two"):gmatch("%a+") do for c in w:gmatch("%a+") do show(c) end end
			for at in ("a|b|"):gmatch("()|") do show(at) end
			for x in ("a,b"):gmatch("[^x]") do show(x) end
		]=] },
		{ "gmatch of nothing", [=[
			for x in ("a,,b"):gmatch("([^,]*)") do show(x) end
			for line in ("a\n\nb"):gmatch("([^\n]*)\n?") do show(line) end
			for x in (""):gmatch("x*") do show(x) end
		]=], only = "5.1" },
		{ "gsub", [=[
			local function g(s, p, r) local a, b = s:gsub(p, r) show(a) show(b) show((s:gsub(p, r))) end
			g("hello", "l", "L") g("hello", "x", "y") g("hello", "", "-") g("hello", "^h", "J") g("hello", "^e", "J") g("hello", "o$", "0")
			g("a.b", "%.", "%%") g("a b", "(%a) (%a)", "%2 %1") g("ab", "%a", "<%0>") g("ab", "%a", "<%1>") g("price", "price", "$5 $& $1 $$")
			g("a+b", "([^%w])", "%%%1") g("abc", "%w", function(c) if c == "b" then return nil end return c .. c end)
			g("abc", "b", function() return false end) g("abc", "b", function() return 5 end) g("k=v", "(%w)=(%w)", function(k, v) return v .. k end)
			g("5", "5", 6) g("aXbX", "X", "")
		]=] },
		{ "gsub of nothing", [=[
			show(("abc"):gsub("%w*", "x")) show(("a b"):gsub("%s*", "-")) show(("abc"):gsub(".-", "-")) show(("abc"):gsub("$", "!")) show(("a  b"):gsub("^%s*", "_"))
		]=], only = "5.1" },
		{ "errors", [=[
			local function try(f, a, b)
				local ok, err = pcall(f, a, b)
				show(ok)
				if type(err) == "string" then show((err:gsub("^[^\n']-:%d+: ", ""))) elseif type(err) ~= "table" then show(err) else show("a table") show(err.code) end
			end
			try(function() error("plain") end) try(function() error("no position", 0) end) try(function() error({ code = 7 }) end)
			try(function() local ok, err = pcall(error, "inner", 0) error(err .. "+", 0) end)
			try(function(a, b) return a + b end, 1, 2) try(function() end) try(function(a) error(a, 0) end, 42)
			local ok, a, b = pcall(function() return 1, 2 end) show(ok) show(a) show(b)
			try(function(a) return a + 1 end) show((pcall(function(a) return a * 2 end, "x"))) try(function(a) return 1 - a end, {}) try(function(a) return -a end, true)
			try(function(a) return a.x end) try(function(a) return a.x.y end, {}) try(function(a) a.x = 1 end) try(function(a) return a[1] end, 5)
			try(function(a) return a .. "x" end) try(function(a) return "x" .. a end, {}) try(function(a) return #a end)
			try(function(a) return a < 1 end) try(function(a) return a > 1 end) try(function(a) return a <= "x" end, 1) try(function(a, b) return a < b end, {}, {})
			try(function(a) return a:find("x") end) try(function(a) return a:lower() end, true) try(function(a) return a:nope() end, {})
			try(function(a) local t = {} t[a] = 1 end)
			show((pcall(function() local t, zero = {}, 0 t[zero / zero] = 1 end)))
			show((pcall(function() for _ in ipairs(nil) do end end))) show((pcall(function() for _ in pairs(nil) do end end)))
			show((pcall(function() return table.concat({ {} }) end))) show((pcall(function() return ("x"):gsub("x", function() return {} end) end)))
			show((pcall(function() return ("x"):gsub("x", "%2") end))) show((pcall(function() return tostring(nil) + 1 end)))
			local function deep(n) return 1 + deep(n + 1) end
			show((pcall(deep, 1)))
		]=] },
		{ "weak keys", [=[
			local memo = setmetatable({}, { __mode = "k" })
			local a, b = {}, {}
			show(memo[a])
			memo[a] = "seen"
			show(memo[a]) show(memo[b])
			memo[a] = nil
			show(memo[a])
		]=] },
		{ "the host", [=[
			local h = mw.host
			show(h.list[1]) show(h.list[2].name) show(#h.list) show(h.text) show(h.missing) show(h.flag)
			show(h.join({ "a", { b = "c" } })) show(h.join({})) show(h:describe("\195\169")) show(h.describe("x")) show(h.nothing())
			local seen = setmetatable({}, { __mode = "k" })
			seen[h.self()] = "same table"
			show(seen[h.self()]) show(h.self().text)
		]=] },
	},
	edge = [[
		local function evaluate(text, digits)
			local cells = { text, tostring(digits), tostring(#text) }
			local sparse = {} sparse[0] = "zero" sparse[1] = "one"
			local cleared = { a = 1 } cleared.a = nil
			return {
				tables = { { title = "", headers = { "a", "b" }, rows = { cells, {} }, rof = nil } },
				warnings = {}, sparse = sparse, cleared = cleared,
			}
		end
		return { evaluate = evaluate, ["two-results"] = function() return ("ab"):gsub("a", "b") end, fails = function() error("caf\195\169") end }
	]],
	rejected = {
		{ "goto", "goto done ::done::" },
		{ "repeat", "repeat until true" },
		{ "...", "local function f(...) return ... end" },
		{ "operator //", "local x = 1 // 2" },
		{ "operator &", "local x = 1 & 2" },
		{ "global foo", "foo = 1" },
		{ "global print", "print(1)" },
		{ "global select", "local x = select" },
		{ "library function string.rep", "local x = string.rep('a', 2)" },
		{ "library function table.?", "local k = 'sort' local x = table[k]" },
		{ "assignment to a loop variable", "for i = 1, 2 do i = 3 end" },
		{ "for with a step", "local s = 1 for i = 1, 2, s do end" },
		{ "for with several values", "local t = {} for k in next, t do end" },
		{ "list and keys", "local t = { 1, x = 2 }" },
		{ "require of an unknown module", "local x = require('foo')" },
	},
	-- the build cannot know so the runtime has to throw past pcall
	thrown = {
		{ "format %d", "return ('%d'):format(1)" },
		{ "format %s", "return ('%s'):format(1)" },
		{ "pattern %b", "return ('x'):find('%b()')" },
		{ "pattern %f", "return ('x'):find('%f[%a]')" },
		{ "pattern %1", "return ('xx'):find('(x)%1')" },
		{ "pattern without ]", "return ('x'):find('[a')" },
		{ "gmatch with ^", "return ('x'):gmatch('^x')" },
		{ "gsub with a limit", "return ('x'):gsub('x', 'y', 1)" },
		{ "gsub with a table", "return ('x'):gsub('x', {})" },
		{ "() in gsub", "return ('x'):gsub('()', '')" },
		{ "tonumber with a base", "return tonumber('10', 2)" },
		{ "tostring of a table", "return tostring({})" },
		{ "error level 2", "error('x', 2)" },
		{ "table.insert with a position", "table.insert({}, 1, 2)" },
		{ "table.insert of two results", "local function two() return 1, 2 end table.insert({}, two())" },
		{ "table.remove with a position", "table.remove({ 1 }, 1)" },
		{ "another metatable", "setmetatable({}, { __index = {} })" },
		{ "field of a string", "local s = 'x' return s.len" },
		{ "call of nil", "local f = nil f()" },
	},
}
