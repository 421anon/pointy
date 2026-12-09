import { readFileSync } from "node:fs";
import { Type } from "@earendil-works/pi-ai";
import { defineTool, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import type { Static } from "typebox";

const stepInfoScript = readFileSync(new URL("./step-info.sh", import.meta.url), "utf8");
const stepInfoExpression = readFileSync(new URL("./step-info.nix", import.meta.url), "utf8");

const stepInfoParameters = Type.Object({
	steps: Type.Optional(
		Type.Array(Type.Integer({ minimum: 0 }), {
			description: "Step ids to inspect (returns name, type, upstream/downstream deps, projects, srcFiles, outputPath, and built status)",
		}),
	),
	search: Type.Optional(
		Type.String({
			description: "Case-insensitive regex to match step names, types, or srcFiles paths without dumping step notes",
		}),
	),
	nextIds: Type.Optional(
		Type.Boolean({
			description: "When true, return nextStepId and nextProjectId",
		}),
	),
	includeNotes: Type.Optional(
		Type.Boolean({
			description: "Include full step note fields and search note text (default false)",
		}),
	),
});

const shellQuote = (text: string) => `'${text.replaceAll("'", `'\\''`)}'`;

const stepInfoTool = defineTool({
	name: "step_info",
	label: "Step info",
	description:
		"Inspect Pointy steps, dependencies, projects, output paths, and next unused IDs as compact JSON without dumping large step notes. Pass steps, search, and/or nextIds.",
	parameters: stepInfoParameters,
	prepareArguments: (args) => {
		const params = args as Static<typeof stepInfoParameters>;
		if (
			typeof params !== "object" ||
			params === null ||
			((!params.steps || params.steps.length === 0) && !params.search && !params.nextIds)
		) {
			throw new Error('Pass at least one of "steps", "search", or "nextIds": true.');
		}
		return params;
	},

	async execute(_toolCallId, params, signal, onUpdate, ctx) {
		const stepsCsv = (params.steps ?? []).join(",");
		const searchPattern = params.search ?? "";
		const wantNextIds = params.nextIds ? "true" : "false";
		const includeNotes = params.includeNotes ? "true" : "false";
		const command = [
			"bash",
			"-c",
			stepInfoScript,
			"step_info",
			stepsCsv,
			searchPattern,
			wantNextIds,
			includeNotes,
			stepInfoExpression,
		]
			.map(shellQuote)
			.join(" ");
		const { result, isError } = await ctx.executeTool("bash", { command }, { signal, onUpdate });
		return { content: result.content, details: result.details, isError };
	},
});

export default function (pi: ExtensionAPI) {
	pi.registerTool(stepInfoTool);
}
