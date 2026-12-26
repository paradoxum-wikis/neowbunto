#!/usr/bin/env lua
local util = dofile("scripts/util.lua")
util.ensure_fennel()
local compile = dofile("scripts/js_compile.lua")
local snippets = dofile("tests/js_snippets.lua")

local is_51 = _VERSION == "Lua 5.1"
local dir = "dist/js/"
util.mkdir_p("dist/js")

local runtime = util.read("scripts/js_runtime.js")

local function build(name)
	local lua = util.read(dir .. name .. ".lua")
	util.write(dir .. name .. ".js", compile(lua, name .. ".lua", runtime))
	return lua
end

local seed = 42
local function random(n)
	seed = (seed * 16807) % 2147483647
	return seed % n
end

local function random_number()
	local shape = random(6)
	local n
	if shape == 0 then
		n = random(100000)
	elseif shape == 1 then
		n = random(1000000) / 10 ^ (random(6) + 1)
	elseif shape == 2 then
		-- exact ties for %.2f
		n = random(100000) / 2 ^ (random(5) + 1)
	elseif shape == 3 then
		n = random(1000000) * 10 ^ (random(40) - 20)
	elseif shape == 4 then
		n = (random(2147483646) * 2 ^ 22 + random(4194304)) * 2 ^ (random(120) - 90)
	else
		n = (random(100000) * 1000000000 + random(1000000000)) * 5 / 10 ^ random(16)
	end
	local text = ("%.17g"):format(random(3) == 0 and -n or n)
	-- a float and never an integer of newer Lua
	return text:find("[.e]") and text or text .. ".0"
end

local function numbers()
	local pairs_of = {}
	for i = 1, 3000 do
		pairs_of[i] = "{ " .. random_number() .. ", " .. random_number() .. " }"
	end
	return "for _, pair in ipairs({ " .. table.concat(pairs_of, ", ") .. [[ }) do
		local a, b = pair[1], pair[2]
		show(a) show(("%.2f"):format(a)) show(("%.3f"):format(a)) show(("%.15g"):format(a))
		show(tonumber(tostring(a)) == a) show(a * b) show(a - b) show(a / 7) show(a < b) show(a <= a)
		]] .. (is_51 and "show(a % b) show(math.floor(a))" or "") .. " end"
end

local FRAGMENTS = {
	"a", "Z", "7", "42", " ", "  ", "\n", "\t", "$DPS$", "$FNC-TOTAL-X$", "FNC-", "FSE-", "ROFBUG", "$", "%", "|", "||", "|-|", "=", "!!", "!",
	"{{", "}}", "{{#expr:1+2}}", "{{Tabber|", "<tabber>", "</tabber>", "<var>", "</var>", "<ref name=\"a\">", "</ref>", "<ref/>", "<!--", "-->",
	"[[", "]]", "[", "]", "(", ")", ",", ";", ".", "-", "--", "+", "1-3", "2A", "@3@", "file:", "Name", "_ROF", "\195\169", "\226\128\147", "'", "\"",
	"/", "style=\"x\" |", "group='b'", "1,234.5", "x:12: ", "eval: ",
}

local function patterns(engine)
	local seen, list = {}, {}
	for call, at in engine:gmatch("([gmf]%l+)%(%l*,? ?()\"") do
		if call == "find" or call == "match" or call == "gmatch" or call == "gsub" then
			local stop = at + 1
			while engine:sub(stop, stop) ~= '"' do
				stop = stop + (engine:sub(stop, stop) == "\\" and 2 or 1)
			end
			local literal = engine:sub(at, stop)
			local plain = engine:match("^, [^\n]-, true%)", stop + 1)
			if not seen[literal] and not plain then
				seen[literal] = true
				list[#list + 1] = literal
			end
		end
	end
	return list
end

local function matching(engine)
	local loadstring = loadstring or load
	local usable, subjects = {}, {}
	local all = patterns(engine)
	for _, literal in ipairs(all) do
		local pattern = loadstring("return " .. literal)()
		-- newer Lua steps differently after an empty match
		if is_51 or not (""):find(pattern) then
			usable[#usable + 1] = literal
		end
	end
	for i = 1, 150 do
		local parts = {}
		for j = 1, 1 + random(12) do
			parts[j] = FRAGMENTS[1 + random(#FRAGMENTS)]
		end
		subjects[i] = ("%q"):format(table.concat(parts)):gsub("\\\n", "\\n")
	end
	print(("  %d of %d engine patterns on %d texts"):format(#usable, #all, #subjects))
	return "local patterns = { " .. table.concat(usable, ", ") .. " }\nlocal subjects = { " .. table.concat(subjects, ", ") .. [[ }
	for _, p in ipairs(patterns) do for _, s in ipairs(subjects) do
		local a, b, c, d = s:find(p) show(a) show(b) show(c) show(d)
		a, b, c = s:match(p, 3) show(a) show(b) show(c)
		if not p:find("()", 1, true) then a, b = s:gsub(p, "<%0>") show(a) show(b) end
		if p:sub(1, 1) ~= "^" then for x, y in s:gmatch(p) do show(x) show(y) end end
	end end]]
end

local function read(path)
	local file = assert(io.open(path, "rb"), path)
	local text = file:read("*a"):gsub("\r\n", "\n")
	file:close()
	return text
end

local log = {}
local function push(text)
	log[#log + 1] = text
end

local self = { text = "self" }
mw = {
	log = push,
	addWarning = push,
	text = {
		unstripNoWiki = function(s) return s end,
		nowiki = function(s) return s end,
	},
	language = {
		getContentLanguage = function()
			return { formatNum = function(_, n) return ("%.10f"):format(n) end }
		end,
	},
	title = { getCurrentTitle = function() return { text = "Caf\195\169" } end },
	uri = { encode = function(s) return s end },
	host = {
		list = { 1, { name = "two" } },
		text = "\195\169\240\159\152\128",
		flag = true,
		join = function(t) return #t .. " " .. (t[2] and t[2].b or "") end,
		describe = function(a, b) return (b or a) .. "!" end,
		nothing = function() end,
		self = function() return self end,
	},
}
math.randomseed = function() end
math.random = function(from) return from end

local records = {}
local function record(name, run, ...)
	log = {}
	local ok, out = pcall(run, ...)
	records[#records + 1] = table.concat({ name, ok and (out or "") or "THROW " .. tostring(out), table.concat(log, "\n") }, "\2")
end

local function write_records(name)
	local file = assert(io.open(dir .. name, "wb"))
	file:write(table.concat(records, "\1"))
	file:close()
	records = {}
end

util.compile_fennel("src/init.fnl", dir .. "engine.lua")
util.compile_fennel("src/editor.fnl", dir .. "editor.lua")
util.compile_fennel("tests/mwexpr.fnl", dir .. "mwexpr.lua")
local engine = build("engine")
build("editor")
build("mwexpr")

local SHOW = "local function show(v) mw.log(type(v) .. ' ' .. tostring(v)) end\n"
local source, names, skipped = {}, {}, 0
local function add(name, body)
	names[#names + 1] = name
	source[#source + 1] = ("[%q] = function()\n%s end"):format(name, body)
end
for _, snippet in ipairs(snippets.same) do
	if snippet.only and not is_51 then
		skipped = skipped + 1
	else
		add(snippet[1], snippet[2])
	end
end
add("random numbers", numbers())
add("engine patterns", matching(engine))
util.write(dir .. "snippets.lua", SHOW .. "return {\n" .. table.concat(source, ",\n") .. "\n}\n")
build("snippets")

local basic_tostring = tostring
if not is_51 then
	function tostring(v)
		return type(v) == "number" and ("%.14g"):format(v) or basic_tostring(v)
	end
end
local run = assert(loadfile(dir .. "snippets.lua"))()
for _, name in ipairs(names) do
	record(name, run[name])
end
write_records("snippets.txt")
tostring = basic_tostring
print(("  %d snippets and %d skipped on %s"):format(#names, skipped, _VERSION))

source = {}
for i, snippet in ipairs(snippets.thrown) do
	source[i] = ("[%q] = function() return pcall(function() %s end) end"):format(snippet[1], snippet[2])
end
util.write(dir .. "thrown.lua", "return {\n" .. table.concat(source, ",\n") .. "\n}\n")
build("thrown")

util.write(dir .. "edge.lua", snippets.edge)
build("edge")

for _, snippet in ipairs(snippets.rejected) do
	local ok, err = pcall(compile, "\n" .. snippet[2], "bad.lua", runtime)
	local first = tostring(err):match("[^\n]*")
	if ok or not (first:find(snippet[1], 1, true) and first:find("bad.lua:2:", 1, true)) then
		util.die("js FAIL: expected a build error about " .. snippet[1] .. " and got " .. first)
	end
end
print(("  %d constructs are build errors"):format(#snippets.rejected))

local mwexpr = assert(loadfile(dir .. "mwexpr.lua"))().eval
local function frame(text)
	return {
		args = { text },
		callParserFunction = function(_, call) return mwexpr(call.args[1]) end,
		preprocess = function(_, s) return (s:gsub("{{#expr:(.-)}}", mwexpr)) end,
	}
end
local chunk = assert(loadfile(dir .. "engine.lua"))
local function page(text)
	-- evaluate put its own there
	mw.addWarning = push
	-- the wiki runs the module anew for every page
	for name in pairs(package.preload) do
		package.loaded[name] = nil
	end
	return chunk().heeho(frame(text))
end

for name in pairs(package.preload) do
	package.loaded[name] = nil
end
-- one module and one frame for every page like in the editor
local editor_frame = frame()
function mw.getCurrentFrame() return editor_frame end
local editor = assert(loadfile(dir .. "editor.lua"))()
local function data(text, digits)
	local result = editor.evaluate(text, digits)
	local lines = {}
	for _, t in ipairs(result.tables) do
		lines[#lines + 1] = t.title .. "\n" .. table.concat(t.headers, "||")
		for _, rows in ipairs({ t.rows, t.rof }) do
			lines[#lines + 1] = "rows"
			for _, row in ipairs(rows) do
				lines[#lines + 1] = table.concat(row, "||")
			end
		end
	end
	for _, warning in ipairs(result.warnings) do
		lines[#lines + 1] = warning.message .. warning.name .. tostring(warning.text)
	end
	return table.concat(lines, "\n")
end

local folders = { "tests/towers" }
for _, folder in ipairs(arg) do
	folders[#folders + 1] = folder
end
for _, folder in ipairs(folders) do
	local list = assert(io.popen(util.is_win and 'dir /b "' .. folder:gsub("/", "\\") .. '\\*.wiki"' or 'cd "' .. folder .. '" && ls *.wiki'))
	for name in list:lines() do
		local path = folder .. "/" .. name:gsub("\r", "")
		local text = read(path)
		record(path, page, text)
		record("2 " .. path, data, text, 2)
		record("10 " .. path, data, text, 10)
	end
	list:close()
end
write_records("pages.txt")

if not util.exec("bun tests/js_test.js") then
	os.exit(1)
end
