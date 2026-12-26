#!/usr/bin/env lua
-- src/init.fnl -> dist/neowbunto.lua

local util = dofile("scripts/util.lua")
util.ensure_fennel()

local raw_path = "dist/neowtext.raw.lua"
local out_path = "dist/neowbunto.lua"

util.mkdir_p("dist")

util.compile_fennel("src/init.fnl", raw_path)

local raw = util.read(raw_path)
if not raw or raw == "" then
	util.die("build FAIL: empty fennel output: " .. raw_path)
end

local minified, stats = util.minify_source(raw, { optimize = true })
local header = "-- MIT License https://github.com/paradoxum-wikis/neowbunto\n"
minified = header .. minified
util.write(out_path, minified)
os.remove(raw_path)

local lines = 1
for _ in minified:gmatch("\n") do
	lines = lines + 1
end
print(string.format(
	"built %s (%d bytes, %d lines, minified+optimized, renamed %d local(s), removed %d node(s))",
	out_path,
	#minified,
	lines,
	stats.renameCount or 0,
	stats.nodeRemoveCount or 0
))
