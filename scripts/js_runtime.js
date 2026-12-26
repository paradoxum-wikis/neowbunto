// nil is undefined and several results are one JS array
// each char of a string is one UTF-8 byte so lengths and order match Lua

class LuaError extends Error {
	constructor(value) {
		super(decode(String(value)));
		this.value = value;
	}
}

// errors get the position that they have in the minified module
const POSITION = "Module:Neowbunto:1: ";

function fail(message) {
	throw new LuaError(POSITION + message);
}

// not a LuaError so pcall cannot hide it
function unsupported(what) {
	throw new Error(what + " is not supported by js_runtime.js");
}

// shared until the first write
const NO_LIST = [undefined];
const NO_HASH = new Map();

class Table {
	// list[0] is unused and the last item is never nil
	constructor(list = NO_LIST, hash = NO_HASH) {
		this.list = list;
		this.hash = hash;
		this.host = false;
	}

	get(key) {
		if (typeof key === "number" && key > 0 && key < this.list.length) {
			const value = this.list[key];
			if (value !== undefined) return value;
		}
		return this.hash.get(key);
	}

	set(key, value) {
		const { list } = this;
		if (typeof key === "number") {
			if (key === list.length) {
				if (value !== undefined) this.push(value);
				return this;
			}
			if (key > 0 && key < list.length && Number.isInteger(key)) {
				list[key] = value;
				if (value === undefined) trimList(list);
				return this;
			}
			if (key !== key) fail("table index is NaN");
		}
		if (key === undefined) fail("table index is nil");
		// cleared keys stay so that pairs can clear while it runs
		if (value !== undefined || this.hash.has(key)) {
			if (this.hash === NO_HASH) this.hash = new Map();
			this.hash.set(key, value);
		}
		return this;
	}

	push(value) {
		if (this.list === NO_LIST) this.list = [undefined, value];
		else this.list.push(value);
		if (this.hash === NO_HASH) return;
		const { list, hash } = this;
		for (let next; (next = hash.get(list.length)) !== undefined;) {
			hash.set(list.length, undefined);
			list.push(next);
		}
	}
}

function trimList(list) {
	while (list.length > 1 && list[list.length - 1] === undefined) list.pop();
	return list;
}

function listOf(list) {
	return new Table(trimList(list));
}

function index(object, key) {
	if (object instanceof Table) return object.get(key);
	return badIndex(object);
}

function field(object, key) {
	if (object instanceof Table) return object.hash.get(key);
	return badIndex(object);
}

function setIndex(object, key, value) {
	if (object instanceof Table) object.set(key, value);
	else badIndex(object);
}

function badIndex(object) {
	if (typeof object === "string") unsupported("indexing a string");
	fail(`attempt to index a ${type(object)} value`);
}

function method(object, name, ...args) {
	const callee = field(object, name);
	if (callee === undefined)
		fail(`attempt to call method '${name}' (a nil value)`);
	// functions of the host get no self
	return object.host ? callee(...args) : callee(object, ...args);
}

function self(value) {
	if (typeof value === "string") return value;
	if (value instanceof Table)
		unsupported("a table method named like a string method");
	return fail(`attempt to index a ${type(value)} value`);
}

function length(value) {
	if (value instanceof Table) return value.list.length - 1;
	if (typeof value === "string") return value.length;
	return fail(`attempt to get length of a ${type(value)} value`);
}

function ipairs(table) {
	return checkTable(table, "ipairs").list;
}

// callers skip nil values
function pairs(table) {
	const { list, hash } = checkTable(table, "pairs");
	if (list.length === 1) return hash;
	return hash === NO_HASH ? list.entries() : [...list.entries(), ...hash];
}

function checkTable(value, name) {
	if (value instanceof Table) return value;
	return fail(
		`bad argument #1 to '${name}' (table expected, got ${type(value)})`,
	);
}

function first(result) {
	return result instanceof Array ? result[0] : result;
}

function results(result) {
	return result instanceof Array ? result : [result];
}

function nth(result, i) {
	return result instanceof Array ? result[i] : i === 0 ? result : undefined;
}

function number(value) {
	if (typeof value === "number") return value;
	const converted = typeof value === "string" ? tonumber(value) : undefined;
	if (converted === undefined)
		fail(`attempt to perform arithmetic on a ${type(value)} value`);
	return converted;
}

function mod(a, b) {
	return a - Math.floor(a / b) * b;
}

function pow(a, b) {
	// C has 1 where JS has NaN
	if (a === 1 || (a === -1 && Math.abs(b) === Infinity)) return 1;
	return a ** b;
}

function lt(a, b) {
	return comparable(a, b) && a < b;
}

function le(a, b) {
	return comparable(a, b) && a <= b;
}

function gt(a, b) {
	return comparable(b, a) && a > b;
}

function ge(a, b) {
	return comparable(b, a) && a >= b;
}

function comparable(a, b) {
	if (typeof a === "number" && typeof b === "number") return true;
	if (typeof a === "string" && typeof b === "string") return true;
	const [left, right] = [type(a), type(b)];
	if (left === right) return fail(`attempt to compare two ${left} values`);
	return fail(`attempt to compare ${left} with ${right}`);
}

function text(value) {
	if (typeof value === "string") return value;
	if (typeof value === "number") return numberText(value);
	return fail(`attempt to concatenate a ${type(value)} value`);
}

function numberText(n) {
	const short = String(n);
	// JS prints the shortest digits and up to 14 of them are the same
	if (short.length < 15 && Math.abs(n) >= 1e-4 && n - n === 0) return short;
	return general(n, 14);
}

function notFinite(n) {
	// x86 sets the sign of the NaN that arithmetic makes
	return n !== n ? "-nan" : n < 0 ? "-inf" : "inf";
}

// JS rounds exact ties away from zero but C rounds them to even
function tieToEven(rounded, truncated) {
	return "13579".includes(rounded.at(-1)) ? truncated : rounded;
}

function fixed(n, digits) {
	if (n - n !== 0) return notFinite(n);
	if (Object.is(n, -0)) return "-" + fixed(0, digits);
	// toFixed switches to exponents there
	if (Math.abs(n) >= 1e21)
		return BigInt(n) + (digits ? "." + "0".repeat(digits) : "");
	const rounded = n.toFixed(digits);
	// only halves of the last digit are odd here
	if (Math.abs(n * 2 ** (digits + 1)) % 2 !== 1) return rounded;
	return tieToEven(rounded, n.toFixed(digits + 1).slice(0, digits ? -1 : -2));
}

function general(n, precision) {
	if (n - n !== 0) return notFinite(n);
	if (n === 0) return Object.is(n, -0) ? "-0" : "0";
	let [digits, exponent] = n.toExponential(precision - 1).split("e");
	const [longer] = n.toExponential(precision).split("e");
	if (
		longer.endsWith("5") &&
		n.toExponential(99).startsWith(longer + "0".repeat(99 - precision))
	)
		digits = tieToEven(digits, longer.slice(0, -1));
	if (exponent >= -4 && exponent < precision)
		return String(Number(digits + "e" + exponent));
	digits = digits.replace(/\.?0+$/, "");
	return `${digits}e${exponent[0]}${exponent.slice(1).padStart(2, "0")}`;
}

const DECIMAL = /^[\t-\r ]*[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?[\t-\r ]*$/;
// strtod reads these too
const OTHER =
	/^[\t-\r ]*([+-]?)(?:(inf(?:inity)?)|(nan)|0x(?=\.?[\da-f])([\da-f]*)\.?([\da-f]*)(?:p([+-]?\d+))?)[\t-\r ]*$/i;

function tonumber(value, base) {
	if (base !== undefined) unsupported("tonumber with a base");
	if (typeof value === "number") return value;
	if (typeof value !== "string") return undefined;
	if (DECIMAL.test(value)) return Number(value);
	const match = OTHER.exec(value);
	if (!match) return undefined;
	const [, sign, inf, nan, whole, fraction, exponent = 0] = match;
	const size = inf
		? Infinity
		: nan
			? NaN
			: Number("0x" + whole + fraction) *
				2 ** (exponent - 4 * fraction.length);
	return sign === "-" ? -size : size;
}

function type(value) {
	if (value === undefined) return "nil";
	return value instanceof Table ? "table" : typeof value;
}

function tostring(value) {
	if (typeof value === "string") return value;
	if (typeof value === "number") return numberText(value);
	if (value === undefined) return "nil";
	if (typeof value === "boolean") return String(value);
	return unsupported("tostring of a " + type(value));
}

function error(message, level = 1) {
	if (level !== 0 && level !== 1) unsupported("error level " + level);
	if (level === 1 && typeof message === "string") fail(message);
	throw new LuaError(message);
}

function pcall(callee, ...args) {
	try {
		return [true, ...results(callee(...args))];
	} catch (thrown) {
		if (thrown instanceof LuaError) return [false, thrown.value];
		if (thrown instanceof RangeError && /call stack/.test(thrown.message))
			return [false, "stack overflow"];
		throw thrown;
	}
}

function next(table, key) {
	let found = key === undefined;
	for (const [k, v] of pairs(checkTable(table, "next"))) {
		if (found && v !== undefined) return [k, v];
		found ||= k === key;
	}
	if (!found) fail("invalid key to 'next'");
}

function setmetatable(table, meta) {
	if (
		table.list !== NO_LIST ||
		table.hash !== NO_HASH ||
		meta.list !== NO_LIST ||
		String([...meta.hash]) !== "__mode,k"
	)
		unsupported("a metatable other than {__mode = 'k'} on an empty table");
	table.hash = new WeakMap();
	return table;
}

function string(value) {
	if (typeof value === "string") return value;
	if (typeof value === "number") return numberText(value);
	return fail(`bad argument (string expected, got ${type(value)})`);
}

const CLASSES = {
	a: "A-Za-z",
	c: "\\x00-\\x1f\\x7f",
	d: "0-9",
	l: "a-z",
	p: "!-/:-@\\[-`{-~",
	s: "\\t-\\r ",
	u: "A-Z",
	w: "0-9A-Za-z",
	x: "0-9A-Fa-f",
};

const patterns = new Map();

function literal(char) {
	return /\w/.test(char)
		? char
		: "\\x" + char.charCodeAt(0).toString(16).padStart(2, "0");
}

function regExp(pattern) {
	const known = patterns.get(pattern);
	if (known) return known;
	const anchored = pattern[0] === "^";
	const positions = [];
	let captures = 0;
	let source = "";
	let i = anchored ? 1 : 0;
	const bad = (what) =>
		unsupported(`${what} in pattern ${JSON.stringify(pattern)}`);

	const escaped = (inSet) => {
		const char = pattern[i++];
		if (char === undefined || /[bfgz0-9]/.test(char))
			bad("%" + (char ?? ""));
		const set = CLASSES[char.toLowerCase()];
		if (!set) return literal(char);
		const negated = char !== char.toLowerCase();
		if (inSet) return negated ? bad("%" + char + " in a set") : set;
		return `[${negated ? "^" : ""}${set}]`;
	};

	const set = () => {
		let out = "[";
		if (pattern[i] === "^") out += pattern[i++];
		const start = i;
		while (i === start || pattern[i] !== "]") {
			const char = pattern[i++];
			if (char === undefined) bad("missing ]");
			if (char === "%") out += escaped(true);
			else if (
				pattern[i] === "-" &&
				i + 1 < pattern.length &&
				pattern[i + 1] !== "]"
			) {
				out += literal(char) + "-" + literal(pattern[i + 1]);
				i += 2;
			} else out += literal(char);
		}
		i++;
		return out + "]";
	};

	while (i < pattern.length) {
		const char = pattern[i++];
		if (char === "(" || char === ")") {
			if (char === "(" && ++captures && pattern[i] === ")")
				positions.push(captures);
			source += char;
			continue;
		}
		if (char === "$" && i === pattern.length) {
			source += "$";
			continue;
		}
		source +=
			char === "%"
				? escaped(false)
				: char === "["
					? set()
					: char === "."
						? "[^]"
						: literal(char);
		if (pattern[i] === "-") {
			source += "*?";
			i++;
		} else if (
			pattern[i] === "*" ||
			pattern[i] === "+" ||
			pattern[i] === "?"
		)
			source += pattern[i++];
	}
	const flags = (anchored ? "y" : "g") + (positions.length ? "d" : "");
	// engines slow a RegExp down once it has a property of its own
	const compiled = {
		re: new RegExp(source, flags),
		positions: positions.length ? positions : null,
	};
	patterns.set(pattern, compiled);
	return compiled;
}

function execute({ re, positions }, s, from) {
	re.lastIndex = from;
	const match = re.exec(s);
	// () captures where it is
	if (match && positions)
		for (const n of positions) match[n] = match.indices[n][0] + 1;
	return match;
}

// 5.1 moves a start past the end back to the end
function startAt(s, init) {
	if (init === undefined) return 0;
	init = number(init);
	const at = init > 0 ? init - 1 : init < 0 ? s.length + init : 0;
	return Math.min(Math.max(at, 0), s.length);
}

function string_find(s, pattern, init, plain) {
	s = string(s);
	pattern = string(pattern);
	const from = startAt(s, init);
	if (plain) {
		const at = s.indexOf(pattern, from);
		return at < 0 ? undefined : [at + 1, at + pattern.length];
	}
	const match = execute(regExp(pattern), s, from);
	if (!match) return undefined;
	const range = [match.index + 1, match.index + match[0].length];
	for (let i = 1; i < match.length; i++) range.push(match[i]);
	return range;
}

function string_find_first(s, pattern, init, plain) {
	s = string(s);
	if (!plain) {
		const match = execute(regExp(string(pattern)), s, startAt(s, init));
		return match ? match.index + 1 : undefined;
	}
	const at = s.indexOf(string(pattern), startAt(s, init));
	return at < 0 ? undefined : at + 1;
}

function captured(match) {
	if (!match) return undefined;
	return match.length < 3 ? match[match.length - 1] : match.slice(1);
}

function string_match(s, pattern, init) {
	s = string(s);
	return captured(execute(regExp(string(pattern)), s, startAt(s, init)));
}

function string_gmatch(s, pattern) {
	s = string(s);
	const compiled = regExp(string(pattern));
	const { re } = compiled;
	if (re.sticky) unsupported("^ in gmatch");
	let at = 0;
	return () => {
		// the loop body may use the same pattern
		const match = execute(compiled, s, at);
		if (match) at = re.lastIndex + (match[0] === "" ? 1 : 0);
		return captured(match);
	};
}

function replacer(replacement) {
	if (typeof replacement === "function")
		return (whole, ...rest) => {
			// the offset and the subject come after the captures
			const value = first(
				rest.length > 2
					? replacement(...rest.slice(0, -2))
					: replacement(whole),
			);
			if (value === undefined || value === false) return whole;
			if (typeof value === "string" || typeof value === "number")
				return text(value);
			return fail(`invalid replacement value (a ${type(value)})`);
		};
	if (replacement instanceof Table) unsupported("gsub with a table");
	replacement = string(replacement);
	return (whole, ...rest) =>
		replacement.replace(/%([^]?)/g, (_, char) => {
			if (char === "") unsupported("% at the end of a replacement");
			if (char === "0" || (char === "1" && rest.length === 2))
				return whole;
			if (char < "1" || char > "9") return char;
			if (char > rest.length - 2) fail("invalid capture index");
			return rest[char - 1];
		});
}

function gsubRegExp(pattern) {
	const { re, positions } = regExp(string(pattern));
	if (positions) unsupported("() in gsub");
	re.lastIndex = 0;
	return re;
}

function string_gsub(s, pattern, replacement, max) {
	if (max !== undefined) unsupported("gsub with a limit");
	const re = gsubRegExp(pattern);
	const replace = replacer(replacement);
	let count = 0;
	const out = string(s).replace(re, (...match) => {
		count++;
		return replace(...match);
	});
	return [out, count];
}

function string_gsub_first(s, pattern, replacement, max) {
	if (max !== undefined) unsupported("gsub with a limit");
	const re = gsubRegExp(pattern);
	const plain = typeof replacement === "string" && !/[%$]/.test(replacement);
	return string(s).replace(re, plain ? replacement : replacer(replacement));
}

function string_byte(s, i = 1, j = i) {
	s = string(s);
	i = number(i);
	if (i < 0) i += s.length + 1;
	if (arguments.length < 3)
		return i > 0 && i <= s.length ? s.charCodeAt(i - 1) : undefined;
	j = number(j);
	if (j < 0) j += s.length + 1;
	const bytes = [];
	for (i = Math.max(i, 1); i <= Math.min(j, s.length); i++)
		bytes.push(s.charCodeAt(i - 1));
	return bytes.length > 1 ? bytes : bytes[0];
}

function string_sub(s, i, j = -1) {
	s = string(s);
	i = number(i);
	j = number(j);
	if (i < 0) i += s.length + 1;
	if (j < 0) j += s.length + 1;
	return j < 1 ? "" : s.slice(Math.max(i - 1, 0), j);
}

const NOT_ASCII = /[^\x00-\x7f]/;

function string_lower(s) {
	s = string(s);
	return NOT_ASCII.test(s)
		? s.replace(/[A-Z]+/g, (run) => run.toLowerCase())
		: s.toLowerCase();
}

function string_upper(s) {
	s = string(s);
	return NOT_ASCII.test(s)
		? s.replace(/[a-z]+/g, (run) => run.toUpperCase())
		: s.toUpperCase();
}

function string_format(format, value) {
	const spec = /^%\.(\d{1,2})([fg])$/.exec(string(format));
	if (!spec) unsupported("format " + JSON.stringify(format));
	const print = spec[2] === "f" ? fixed : general;
	return print(number(value), Number(spec[1]));
}

function table_insert(table, value) {
	if (arguments.length !== 2) unsupported("table.insert with a position");
	if (value !== undefined) checkTable(table, "insert").push(value);
}

function table_remove(table, position) {
	if (position !== undefined) unsupported("table.remove with a position");
	const { list } = checkTable(table, "remove");
	if (list.length === 1) return undefined;
	const value = list.pop();
	trimList(list);
	return value;
}

function table_concat(table, separator = "", from = 1, to = length(table)) {
	let out = "";
	for (let i = from; i <= to; i++) {
		const value = table.get(i);
		if (typeof value !== "string" && typeof value !== "number")
			fail(
				`invalid value (${type(value)}) at index ${i} in table for 'concat'`,
			);
		out += i === from ? text(value) : separator + text(value);
	}
	return out;
}

function table_sort(table, before = lt) {
	const { list } = checkTable(table, "sort");
	const sorted = list
		.slice(1)
		.sort((a, b) =>
			truthy(before(a, b)) ? -1 : truthy(before(b, a)) ? 1 : 0,
		);
	for (let i = 0; i < sorted.length; i++) list[i + 1] = sorted[i];
}

function truthy(result) {
	const value = first(result);
	return value !== undefined && value !== false;
}

const math_huge = Infinity;
const math_pi = Math.PI;
const math_abs = (x) => Math.abs(number(x));
const math_acos = (x) => Math.acos(number(x));
const math_asin = (x) => Math.asin(number(x));
const math_atan = (x) => Math.atan(number(x));
const math_ceil = (x) => Math.ceil(number(x));
const math_cos = (x) => Math.cos(number(x));
const math_exp = (x) => Math.exp(number(x));
const math_floor = (x) => Math.floor(number(x));
const math_fmod = (x, y) => number(x) % number(y);
const math_log = (x) => Math.log(number(x));
const math_max = (...values) => Math.max(...values.map(number));
const math_min = (...values) => Math.min(...values.map(number));
const math_sin = (x) => Math.sin(number(x));
const math_sqrt = (x) => Math.sqrt(number(x));
const math_tan = (x) => Math.tan(number(x));
const math_random = (from, to) =>
	number(from) + Math.floor(Math.random() * (number(to) - from + 1));
// Math.random seeds itself
const math_randomseed = () => {};
const os_clock = () => performance.now() / 1000;

function once(load) {
	let value;
	return () => (value ??= first(load()));
}

const encoder = new TextEncoder();
const decoder = new TextDecoder();

function encode(value) {
	return value.replace(/[^\x00-\x7f]+/g, (run) => {
		let bytes = "";
		for (const byte of encoder.encode(run))
			bytes += String.fromCharCode(byte);
		return bytes;
	});
}

function decode(value) {
	return value.replace(/[^\x00-\x7f]+/g, (run) =>
		decoder.decode(Uint8Array.from(run, (char) => char.charCodeAt(0))),
	);
}

// an object stays the same table so tables that are keyed by frame work
const known = new WeakMap();

function toLua(value, owner) {
	if (typeof value === "string") return encode(value);
	if (typeof value === "function")
		return (...args) => toLua(value.apply(owner, args.map(toJs)));
	if (value === null || value === undefined) return undefined;
	if (typeof value !== "object") return value;
	let table = known.get(value);
	if (!table) known.set(value, (table = new Table()));
	table.host = true;
	table.list = NO_LIST;
	table.hash = NO_HASH;
	if (Array.isArray(value))
		value.forEach((item, i) => table.set(i + 1, toLua(item)));
	else
		for (const key of Object.keys(value))
			table.set(encode(key), toLua(value[key], value));
	return table;
}

function toJs(value) {
	if (typeof value === "string") return decode(value);
	if (typeof value === "function")
		return (...args) =>
			toJs(first(value(...args.map((arg) => toLua(arg)))));
	if (!(value instanceof Table)) return value;
	const items = [];
	for (let i = 1; i < value.list.length; i++) items.push(toJs(value.list[i]));
	if (value.hash === NO_HASH) return items;
	const entries = [];
	for (const [key, item] of value.hash) {
		if (item === undefined) continue;
		if (typeof key !== "string" && typeof key !== "number")
			unsupported(`a ${type(key)} as key of an object`);
		entries.push([decode(String(key)), toJs(item)]);
	}
	if (entries.length === 0) return items;
	items.forEach((item, i) => entries.push([i + 1, item]));
	return Object.fromEntries(entries);
}
