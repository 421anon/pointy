import path from "node:path";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

const toolHome = process.env.POINTY_TOOL_HOME;
const sessionRoot = toolHome && path.basename(toolHome) === "home" ? path.dirname(toolHome) : undefined;
const pathTools = new Set(["read", "write", "edit", "show_image"]);
const hintTools = new Set(["read", "show_image"]);
const sessionSubdirs = new Set(["worktree", "home", "apply-worktree", "instructions", "tool-socket", "pi-tmp"]);

function expandToolHome(rawPath: string, home: string): string {
	const cleaned = rawPath.startsWith("@") ? rawPath.slice(1) : rawPath;
	if (cleaned === "~" || cleaned === "$HOME" || cleaned === "${HOME}") {
		return home;
	}
	for (const prefix of ["~/", "$HOME/", "${HOME}/"]) {
		if (cleaned.startsWith(prefix)) {
			return `${home}/${cleaned.slice(prefix.length)}`;
		}
	}
	return rawPath;
}

function isMissingSessionHomeSegment(rawPath: string, root: string): boolean {
	const prefix = `${root}/`;
	if (!rawPath.startsWith(prefix)) return false;
	const firstSegment = rawPath.slice(prefix.length).split("/")[0];
	return firstSegment !== "" && !sessionSubdirs.has(firstSegment);
}

export default function (pi: ExtensionAPI) {
	if (!toolHome) return;

	pi.on("tool_call", (event) => {
		if (!pathTools.has(event.toolName)) return undefined;
		const input = event.input as { path?: unknown };
		if (typeof input.path !== "string") return undefined;
		input.path = expandToolHome(input.path, toolHome);
		return undefined;
	});

	if (!sessionRoot) return;

	pi.on("tool_result", (event) => {
		if (!event.isError || !hintTools.has(event.toolName)) return undefined;
		const input = event.input as { path?: unknown };
		if (typeof input.path !== "string" || !isMissingSessionHomeSegment(input.path, sessionRoot)) {
			return undefined;
		}
		const errorText = event.content
			.filter((part) => part.type === "text")
			.map((part) => part.text)
			.join("\n");
		if (!errorText.includes("No such file or directory")) return undefined;
		return {
			content: [
				...event.content,
				{ type: "text", text: `Hint: tool $HOME is ${toolHome}; use ~/... or $HOME/... directly.` },
			],
		};
	});
}
