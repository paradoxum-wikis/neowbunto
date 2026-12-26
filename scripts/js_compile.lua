-- Lua from Fennel -> body of a JS module that runs on js_runtime.js
-- anything the engine does not need is a build error

local util = dofile("scripts/util.lua")
util.ensure_dumbparser()
local parser = dofile(util.dumbparser_bin)

local function set(words)
	local out = {}
	for word in words:gmatch("%S+") do
		out[word] = true
	end
	return out
end

local BASIC = set("error next pcall setmetatable tonumber tostring type")
local NAMESPACES = set("math os string table")
local MULTIPLE = set("next pcall string_byte string_find string_gsub string_match")
local COMPARE = { ["<"] = "lt", ["<="] = "le", [">"] = "gt", [">="] = "ge" }
local EQUAL = { ["=="] = "===", ["~="] = "!==" }
local KINDS = {
	string_byte = "number?",
	string_find = "number?",
	string_format = "string",
	string_gsub = "string",
	string_lower = "string",
	string_sub = "string",
	string_upper = "string",
	table_concat = "string",
	tonumber = "number?",
	tostring = "string",
	type = "string",
}
local RESERVED = set([[
	arguments await break case catch class const continue debugger default delete do else enum eval export
	extends false finally for function if implements import in instanceof interface let new null package
	private protected public return static super switch this throw true try typeof undefined var void while
	with yield mw
]])

local function compile(source, path, runtime)
	local ast, err = parser.parse(source, path)
	if not ast then
		error(err, 0)
	end
	parser.updateReferences(ast)

	local function unsupported(node, what)
		error(parser.formatMessage("Unsupported", node, "%s", what), 0)
	end

	local taken = {}
	for word in pairs(RESERVED) do
		taken[word] = 1
	end
	local in_runtime = {}
	for _, keyword in ipairs({ "function", "const", "class" }) do
		for name in ("\n" .. runtime):gmatch("\n" .. keyword .. " ([%w_]+)") do
			in_runtime[name] = true
			taken[name] = 1
		end
	end

	-- $ cannot be in a Lua name
	local function declare(ident)
		local count = taken[ident.name]
		taken[ident.name] = (count or 0) + 1
		ident.js = count and ident.name .. "$" .. count or ident.name
		return ident.js
	end

	local temps
	local function temp()
		temps[#temps + 1] = "$" .. #temps + 1
		return temps[#temps]
	end

	-- package.preload[name] = package.preload[name] or function
	local modules = {}
	local exports = {}
	local function preloaded(node)
		local target = node.type == "assignment" and node.targets[1].object
		if target and target.object and target.object.name == "package" and not target.object.declaration then
			return node.targets[1].member.value, node.values[1].right
		end
	end
	for _, node in ipairs(ast.statements) do
		local name, load = preloaded(node)
		if name then
			modules[name] = name:gsub("%W", "_")
			local body = load.body.statements
			exports[name] = body[#body].type == "return" and body[#body].values[1]
		end
	end

	local function constant(node)
		return node.type == "literal" and type(node.value) == "string" and node.value or nil
	end

	local UNKNOWN = { type = "unknown" }
	local NIL = { type = "literal" }

	parser.traverseTree(ast, function(node)
		if node.type == "function" or node.type == "for" then
			for _, ident in ipairs(node.parameters or node.names) do
				ident.values = { node.kind == "numeric" and { type = "literal", value = 0 } or UNKNOWN }
			end
			return
		end
		local names = node.type == "declaration" and node.names or node.type == "assignment" and node.targets
		for i, ident in ipairs(names or {}) do
			if ident.type == "identifier" then
				if not ident.declaration then
					unsupported(ident, "global " .. ident.name)
				elseif ident.declaration.parent.type == "for" then
					unsupported(ident, "assignment to a loop variable")
				end
				local last = node.values[#node.values]
				local values = ident.declaration.values or {}
				ident.declaration.values = values
				table.insert(values, node.values[i] or last and last.type == "call" and UNKNOWN or NIL)
			end
		end
	end)

	local function required(node)
		if node.type == "call" and node.callee.name == "require" and not node.callee.declaration then
			return exports[constant(node.arguments[1])] or unsupported(node, "require of an unknown module")
		end
	end

	local function origin(node)
		local declaration = node.type == "identifier" and node.declaration
		if declaration then
			local only
			for _, value in ipairs(declaration.values) do
				if value.type ~= "literal" or value.value ~= nil then
					if only then
						return node
					end
					only = value
				end
			end
			return only and origin(only) or node
		elseif node.type == "lookup" and constant(node.member) then
			local object = origin(node.object)
			for _, item in ipairs(required(object) and required(object).fields or {}) do
				if constant(item.key) == node.member.value then
					return origin(item.value)
				end
			end
		end
		return node
	end

	local function library(node)
		node = origin(node)
		if node.type == "identifier" and not node.declaration and BASIC[node.name] then
			return node.name
		end
		local object = node.object
		if object and object.type == "identifier" and not object.declaration and NAMESPACES[object.name] then
			local name = object.name .. "_" .. (constant(node.member) or "?")
			return in_runtime[name] and name or unsupported(node, "library function " .. name:gsub("_", ".", 1))
		end
	end

	local function library_call(node)
		if node.method then
			local name = "string_" .. node.callee.member.value
			return in_runtime[name] and name
		end
		return required(node) and "require" or library(node.callee)
	end

	local kind

	local function kind_of_local(declaration)
		if declaration.kind == nil then
			declaration.kind = false
			local common
			for i, value in ipairs(declaration.values) do
				local this = kind(value)
				common = (i == 1 or common == this) and this
			end
			declaration.kind = common
		end
		return declaration.kind
	end

	function kind(node)
		if node.type == "literal" then
			return type(node.value)
		elseif node.type == "table" or node.type == "function" then
			return node.type
		elseif node.type == "identifier" then
			return node.declaration and kind_of_local(node.declaration)
		elseif node.type == "unary" then
			return node.operator == "not" and "boolean" or "number"
		elseif node.type == "call" then
			local name = library_call(node)
			return name and KINDS[name]
		elseif node.type == "binary" then
			local op = node.operator
			if op == ".." then
				return "string"
			elseif op == "and" or op == "or" then
				local left, right = kind(node.left), kind(node.right)
				if op == "or" and left then
					left = left:gsub("?", "")
				end
				return left == right and left
			end
			return (COMPARE[op] or EQUAL[op]) and "boolean" or "number"
		end
	end

	-- functions start as single until a return says otherwise
	local functions = {}
	parser.traverseTree(ast, function(node)
		if node.type == "function" then
			node.single = true
			node.returns = {}
			table.insert(functions, node)
			parser.traverseTree(node.body, function(inner)
				if inner.type == "function" then
					return "ignorechildren"
				elseif inner.type == "return" then
					table.insert(node.returns, inner.values)
				end
			end)
		end
	end)

	local function multiple(node)
		local name = library_call(node)
		if name then
			return MULTIPLE[name] and not (name == "string_byte" and #node.arguments < (node.method and 2 or 3))
		end
		return node.method or not origin(node.callee).single
	end

	local function open(node)
		return node.type == "call" and not node.adjustToOne and multiple(node)
	end

	local changed
	repeat
		changed = false
		for _, node in ipairs(functions) do
			for _, values in ipairs(node.returns) do
				if node.single and (#values > 1 or #values == 1 and open(values[1])) then
					node.single = false
					changed = true
				end
			end
		end
	until not changed

	local expr, block

	local function string_literal(value)
		return '"' .. value:gsub('[%c"\\\127-\255]', function(char)
			return ("\\x%02x"):format(char:byte())
		end) .. '"'
	end

	local function number(node)
		return kind(node) == "number" and expr(node) or "number(" .. expr(node) .. ")"
	end

	local function text(node)
		if node.type == "binary" and node.operator == ".." then
			return text(node.left) .. " + " .. text(node.right)
		end
		return kind(node) == "string" and expr(node) or "text(" .. expr(node) .. ")"
	end

	local function named(node)
		if node.type == "identifier" and node.declaration then
			return expr(node), expr(node)
		end
		local value = expr(node)
		local name = temp()
		return "(" .. name .. " = " .. value .. ")", name
	end

	local function condition(node)
		if node.type == "binary" and (node.operator == "and" or node.operator == "or") then
			local op = node.operator == "and" and " && " or " || "
			return "(" .. condition(node.left) .. op .. condition(node.right) .. ")"
		elseif node.type == "unary" and node.operator == "not" then
			return "!" .. condition(node.expression)
		elseif node.type == "identifier" and not node.declaration and NAMESPACES[node.name] then
			return "true"
		end
		local known = kind(node)
		if known == "boolean" then
			return expr(node)
		elseif known and known:find("?", 1, true) then
			return "(" .. expr(node) .. " !== undefined)"
		end
		local value, name = named(node)
		return "(" .. value .. " !== undefined && " .. name .. " !== false)"
	end

	local function list(nodes, keep)
		local out = {}
		for i, node in ipairs(nodes) do
			out[i] = expr(node, keep and i == #nodes)
		end
		return out, #nodes > 0 and open(nodes[#nodes])
	end

	local function spread(nodes)
		local out, is_open = list(nodes, true)
		if is_open then
			out[#out] = "...results(" .. out[#out] .. ")"
		end
		return table.concat(out, ", ")
	end

	local function call(node)
		local name = library_call(node)
		local arguments = spread(node.arguments)
		if name == "require" then
			return "require$" .. modules[node.arguments[1].value], ""
		elseif not node.method then
			return name or expr(node.callee), arguments
		end
		local object = expr(node.callee.object)
		if not name then
			object = object .. ", " .. expr(node.callee.member)
		elseif kind(node.callee.object) ~= "string" then
			object = "self(" .. object .. ")"
		end
		return name or "method", arguments == "" and object or object .. ", " .. arguments
	end

	local function table_constructor(node)
		local fields = node.fields
		if #fields == 0 then
			return "new Table()"
		end
		local values = {}
		for i, item in ipairs(fields) do
			if item.generatedKey then
				values[i] = item.value
			elseif #values > 0 then
				unsupported(node, "table with both a list and keys")
			end
		end
		if #values == #fields then
			return "listOf([undefined, " .. spread(values) .. "])"
		elseif #values > 0 then
			unsupported(node, "table with both a list and keys")
		end
		local out = {}
		for i, item in ipairs(fields) do
			out[i] = ".set(" .. expr(item.key) .. ", " .. expr(item.value) .. ")"
		end
		return "new Table()" .. table.concat(out)
	end

	local function func(node)
		local parameters = {}
		for _, parameter in ipairs(node.parameters) do
			if parameter.type == "identifier" then
				table.insert(parameters, declare(parameter))
			end
		end
		local outer = temps
		temps = {}
		local body = block(node.body)
		if #temps > 0 then
			body = "let " .. table.concat(temps, ", ") .. ";\n" .. body
		end
		temps = outer
		return "(" .. table.concat(parameters, ", ") .. ") => {\n" .. body .. "}"
	end

	local function binary(node)
		local op, left, right = node.operator, node.left, node.right
		if op == ".." then
			return "(" .. text(node) .. ")"
		elseif EQUAL[op] then
			return "(" .. expr(left) .. " " .. EQUAL[op] .. " " .. expr(right) .. ")"
		elseif COMPARE[op] then
			if kind(left) == "number" and kind(right) == "number" then
				return "(" .. expr(left) .. " " .. op .. " " .. expr(right) .. ")"
			end
			return COMPARE[op] .. "(" .. expr(left) .. ", " .. expr(right) .. ")"
		elseif op == "and" or op == "or" then
			local known = kind(left)
			if known == "boolean" then
				return "(" .. expr(left) .. (op == "and" and " && " or " || ") .. expr(right) .. ")"
			elseif known and op == "or" then
				return "(" .. expr(left) .. " ?? " .. expr(right) .. ")"
			end
			local value, name = named(left)
			local test = "(" .. value .. " !== undefined && " .. name .. " !== false ? "
			return test .. (op == "and" and expr(right) .. " : " .. name or name .. " : " .. expr(right)) .. ")"
		elseif op == "%" then
			return "mod(" .. number(left) .. ", " .. number(right) .. ")"
		elseif op == "^" then
			return "pow(" .. number(left) .. ", " .. number(right) .. ")"
		elseif op == "+" or op == "-" or op == "*" or op == "/" then
			return "(" .. number(left) .. " " .. op .. " " .. number(right) .. ")"
		end
		unsupported(node, "operator " .. op)
	end

	-- keep leaves all results of an open call
	function expr(node, keep)
		if node.type == "identifier" then
			if node.declaration then
				return node.declaration.js
			end
			return node.name == "mw" and "mw" or library(node) or unsupported(node, "global " .. node.name)
		elseif node.type == "literal" then
			local value = node.value
			if value == nil then
				return "undefined"
			elseif type(value) == "string" then
				return string_literal(value)
			elseif type(value) == "number" then
				if value ~= value or value == math.huge or value == -math.huge then
					unsupported(node, "division by zero in a constant")
				end
				return ("%.17g"):format(value)
			end
			return tostring(value)
		elseif node.type == "function" then
			return func(node)
		elseif node.type == "table" then
			return table_constructor(node)
		elseif node.type == "lookup" then
			local name = library(node)
			if name then
				return name
			end
			local key = constant(node.member)
			return (key and "field(" or "index(") .. expr(node.object) .. ", " .. expr(node.member) .. ")"
		elseif node.type == "unary" then
			if node.operator == "not" then
				return "!" .. condition(node.expression)
			elseif node.operator == "-" then
				return "(- " .. number(node.expression) .. ")"
			elseif node.operator == "#" then
				return "length(" .. expr(node.expression) .. ")"
			end
			unsupported(node, "operator " .. node.operator)
		elseif node.type == "binary" then
			return binary(node)
		elseif node.type == "call" then
			local callee, arguments = call(node)
			local cut = multiple(node) and not (keep and open(node))
			if cut and in_runtime[callee .. "_first"] then
				callee, cut = callee .. "_first", false
			end
			local code = callee .. "(" .. arguments .. ")"
			return cut and "first(" .. code .. ")" or code
		end
		unsupported(node, node.type == "vararg" and "..." or node.type)
	end

	local function adjust(nodes, count)
		local values, is_open = list(nodes, #nodes < count)
		local before = ""
		if is_open and #values < count then
			local result = temp()
			before = result .. " = " .. values[#values] .. ";\n"
			local start = #values
			for i = start, count do
				values[i] = "nth(" .. result .. ", " .. i - start .. ")"
			end
		end
		for i = #values + 1, count do
			values[i] = "undefined"
		end
		return values, before
	end

	local function store(target, value)
		if target.type == "identifier" then
			return target.declaration.js .. " = " .. value .. ";\n"
		elseif required(origin(target.object)) then
			unsupported(target, "assignment to a field of a module")
		end
		return "setIndex(" .. expr(target.object) .. ", " .. expr(target.member) .. ", " .. value .. ");\n"
	end

	local function extra(values, count)
		local out = ""
		for i = count + 1, #values do
			out = out .. values[i] .. ";\n"
		end
		return out
	end

	local function generic_for(node)
		local names = node.names
		local source = node.values[1]
		if #node.values > 1 then
			unsupported(node, "for with several values after in")
		end
		local iterator = source.type == "call" and not source.callee.declaration and source.callee.name
		if iterator == "ipairs" or iterator == "pairs" then
			local over = iterator .. "(" .. expr(source.arguments[1]) .. ")"
			local key = declare(names[1])
			local value = names[2] and declare(names[2]) or "$value"
			if iterator == "pairs" then
				return ("for (const [%s, %s] of %s) {\nif (%s === undefined) continue;\n"):format(key, value, over, value)
			end
			return ("for (let %s = 1, $list = %s, %s; (%s = $list[%s]) !== undefined; %s++) {\n"):format(
				key, over, value, value, key, key)
		end
		local over = expr(source)
		local key = declare(names[1])
		local head = ("for (let $next = %s, $result, %s; (%s = first($result = $next())) !== undefined; ) {\n"):format(
			over, key, key)
		for i = 2, #names do
			head = head .. "const " .. declare(names[i]) .. " = nth($result, " .. i - 1 .. ");\n"
		end
		return head
	end

	local function numeric_for(node)
		local from, to, step = number(node.values[1]), number(node.values[2]), node.values[3]
		local by = not step and 1 or step.value
		if type(by) ~= "number" or by == 0 then
			unsupported(node, "for with a step that is not a constant")
		end
		local name = declare(node.names[1])
		return ("for (let %s = %s, $end = %s; %s %s $end; %s += %.17g) {\n"):format(
			name, from, to, name, by > 0 and "<=" or ">=", name, by)
	end

	local statements = {}

	function statements.declaration(node)
		local values, before = adjust(node.values, #node.names)
		local out = {}
		for i, ident in ipairs(node.names) do
			out[i] = declare(ident) .. (values[i] == "undefined" and "" or " = " .. values[i])
		end
		return before .. "let " .. table.concat(out, ", ") .. ";\n" .. extra(values, #out)
	end

	function statements.assignment(node)
		local count = #node.targets
		local values, before = adjust(node.values, count)
		if count == 1 then
			return before .. store(node.targets[1], values[1]) .. extra(values, 1)
		end
		-- every value is read before the first store
		local stores = ""
		for i, target in ipairs(node.targets) do
			if target.type == "lookup" and not (target.object.type == "identifier" and constant(target.member)) then
				unsupported(target, "an expression as one of several targets")
			end
			local held = temp()
			before = before .. held .. " = " .. values[i] .. ";\n"
			stores = stores .. store(target, held)
		end
		return before .. extra(values, count) .. stores
	end

	function statements.call(node)
		return expr(node, true) .. ";\n"
	end

	statements["return"] = function(node)
		local values = node.values
		if #values == 0 then
			return "return;\n"
		elseif #values == 1 then
			return "return " .. expr(values[1], true) .. ";\n"
		end
		return "return [" .. spread(values) .. "];\n"
	end

	statements["break"] = function()
		return "break;\n"
	end

	statements["if"] = function(node)
		local out = "if (" .. condition(node.condition) .. ") {\n" .. block(node.bodyTrue) .. "}"
		if node.bodyFalse and #node.bodyFalse.statements > 0 then
			out = out .. " else {\n" .. block(node.bodyFalse) .. "}"
		end
		return out .. "\n"
	end

	statements["while"] = function(node)
		return "while (" .. condition(node.condition) .. ") {\n" .. block(node.body) .. "}\n"
	end

	statements["for"] = function(node)
		local head = node.kind == "numeric" and numeric_for(node) or generic_for(node)
		return head .. block(node.body) .. "}\n"
	end

	function statements.block(node)
		return "{\n" .. block(node) .. "}\n"
	end

	function block(node)
		local out = {}
		for i, statement in ipairs(node.statements) do
			local name, load = preloaded(statement)
			if name and node == ast then
				out[i] = "const require$" .. modules[name] .. " = once(" .. func(load) .. ");\n"
			else
				local emit = statements[statement.type] or unsupported(statement, statement.type)
				out[i] = emit(statement)
			end
		end
		return table.concat(out)
	end

	local main = func({ parameters = {}, body = ast })
	return runtime .. "\nexport default function neowbunto(host) {\nconst mw = toLua(host);\nreturn toJs(first((" .. main .. ")()));\n}\n"
end

return compile
