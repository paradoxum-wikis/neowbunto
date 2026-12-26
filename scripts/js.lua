#!/usr/bin/env lua
local util = dofile("scripts/util.lua")
util.ensure_fennel()
local compile = dofile("scripts/js_compile.lua")

local entry = arg[1] or "src/init.fnl"
local name = entry:match("([^/\\]+)%.fnl$")
name = name == "init" and "neowbunto" or name
local raw_path = "dist/" .. name .. ".raw.lua"
local out_path = "dist/" .. name .. ".js"

util.mkdir_p("dist")
util.compile_fennel(entry, raw_path)
local ok, out = pcall(compile, util.read(raw_path), raw_path, util.read("scripts/js_runtime.js"))
if not ok then
	util.die("js FAIL: " .. out)
end
util.write(out_path, out)
os.remove(raw_path)
print(string.format("built %s (%d bytes)", out_path, #out))
