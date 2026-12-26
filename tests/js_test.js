import { readFileSync } from "node:fs";

const load = async (name) => (await import(`../dist/js/${name}.js`)).default;

let log = [];
const self = { text: "self" };
const mw = {
	log: (text) => void log.push(text),
	addWarning: (text) => void log.push(text),
	text: { unstripNoWiki: (s) => s, nowiki: (s) => s },
	language: {
		getContentLanguage: () => ({ formatNum: (n) => n.toFixed(10) }),
	},
	title: { getCurrentTitle: () => ({ text: "Café" }) },
	uri: { encode: (s) => s },
	getCurrentFrame: () => editorFrame,
	host: {
		list: [1, { name: "two" }],
		text: "é😀",
		flag: true,
		join: (list) => list.length + " " + (list[1]?.b ?? ""),
		describe: (what) => what + "!",
		nothing() {},
		self: () => self,
	},
};
Math.random = () => 0;

// depends on the Lua build: names in errors and the sign of NaN and three digit exponents
const normal = (text) =>
	text
		.replace(/-?nan(\(ind\))?/g, "nan")
		.replace(/(\de[+-])0(\d\d)\b/g, "$1$2")
		.replace(/[\w?]+:\d+: |Module:Neowbunto:1: /g, "")
		.replace(
			/(?:local|global|field|upvalue|method|constant) '[^']*' \((a \w+ value)\)/g,
			"$1",
		)
		.replace(
			/(a \w+ value) \((?:local|global|field|upvalue|method|constant) '[^']*'\)/g,
			"$1",
		)
		.replace(/^string .*stack overflow[^]*$/gm, "string stack overflow");

let failures = 0;
const fail = (name, text) => {
	if (++failures <= 10) console.log(`  FAIL ${name}\n${text}`);
};

const compare = (file, run) => {
	const records = readFileSync(
		new URL(`../dist/js/${file}`, import.meta.url),
		"utf8",
	).split("\x01");
	for (const record of records) {
		const [name, output, logged] = record.split("\x02");
		log = [];
		let got;
		try {
			got = run(name) ?? "";
		} catch (error) {
			got = "THROW " + error.message;
		}
		const lua = normal(output + "\n" + logged).split("\n");
		const js = normal(got + "\n" + log.join("\n")).split("\n");
		const line = lua.findIndex((text, i) => text !== js[i]);
		if (line >= 0)
			fail(
				name,
				`    lua ${line}: ${lua[line].slice(0, 300)}\n    js  ${line}: ${js[line]?.slice(0, 300)}`,
			);
		else if (js.length > lua.length)
			fail(name, `    js has more: ${js[lua.length]}`);
	}
	return records.length;
};

const snippets = (await load("snippets"))(mw);
const snippetCount = compare("snippets.txt", (name) => snippets[name]());

const thrown = (await load("thrown"))(mw);
for (const [name, run] of Object.entries(thrown)) {
	let error;
	try {
		run();
	} catch (caught) {
		error = caught;
	}
	if (!error) fail(name, "    did not throw past pcall");
}

const edge = (await load("edge"))(mw);
const equal = (name, got, expected) => {
	const json = JSON.stringify(got);
	if (json !== JSON.stringify(expected)) fail(name, "    got " + json);
};
equal("nested tables", edge.evaluate("é", 2), {
	tables: [{ title: "", headers: ["a", "b"], rows: [["é", "2", "2"], []] }],
	warnings: [],
	sparse: { 0: "zero", 1: "one" },
	cleared: [],
});
equal("one result", edge["two-results"](), "bb");
try {
	edge.fails();
} catch (error) {
	equal(
		"uncaught error",
		[error instanceof Error, error.message],
		[true, "Module:Neowbunto:1: café"],
	);
}

const { eval: expr } = (await load("mwexpr"))(mw);
const { heeho } = (await load("engine"))(mw);
const { evaluate } = (await load("editor"))(mw);
const frame = (text) => ({
	args: [text],
	callParserFunction: ({ args }) => expr(args[0]),
	preprocess: (text) =>
		text.replace(/\{\{#expr:([^]*?)\}\}/g, (_, body) => expr(body)),
});
const editorFrame = frame();
const data = (text, digits) => {
	const { tables, warnings } = evaluate(text, digits);
	const lines = tables.flatMap(({ title, headers, rows, rof }) => [
		title,
		headers.join("||"),
		...[rows, rof]
			.filter(Boolean)
			.flatMap((rows) => ["rows", ...rows.map((row) => row.join("||"))]),
	]);
	return [
		...lines,
		...warnings.map(({ message, name, text }) => message + name + (text ?? "nil")),
	].join("\n");
};
const pages = compare("pages.txt", (name) => {
	const [, digits, path] = name.match(/^(?:(2|10) )?(.*)$/);
	const text = readFileSync(path, "utf8").replaceAll("\r\n", "\n");
	return digits ? data(text, Number(digits)) : heeho(frame(text));
});

console.log(
	`  JS equals Lua on ${snippetCount} snippets and ${pages / 3} pages with ${failures} failures`,
);
if (failures) process.exit(1);
