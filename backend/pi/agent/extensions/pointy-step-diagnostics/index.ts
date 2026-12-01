import { readFileSync } from "node:fs";
import { Type } from "@earendil-works/pi-ai";
import { defineTool, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import type { Static } from "typebox";

const stepDiagnosticsScript = readFileSync(new URL("./step-diagnostics.sh", import.meta.url), "utf8");
const stepDiagnosticsInvocationExample = '{"step":4242,"tailLines":200}';
const stepDiagnosticsParameters = Type.Object({
	step: Type.Integer({ minimum: 0, description: "Step id whose latest recorded run summary and build log you want to inspect" }),
	tailLines: Type.Optional(Type.Integer({ minimum: 0, description: "Maximum number of trailing log lines to print (default 200; pass 0 for the full raw log)" })),
});

const shellQuote = (text: string) => `'${text.replaceAll("'", `'\\''`)}'`;

const stepDiagnosticsTool = defineTool({
	name: "step_diagnostics",
	label: "Step diagnostics",
	description:
		`Inspect the latest recorded run ledger entry and raw build log for a step. Works across backend restarts and moved commits, and reports Slurm job state, submission errors, runner/publish failures, certification failures, and step/upstream build logs. Pass step as a top-level JSON integer, for example ${stepDiagnosticsInvocationExample}.`,
	parameters: stepDiagnosticsParameters,
	prepareArguments: (args) => {
		if (typeof args !== "object" || args === null || !("step" in args)) {
			throw new Error(`Missing required top-level "step" argument. Retry with step as a top-level JSON property, for example ${stepDiagnosticsInvocationExample}.`);
		}
		return args as Static<typeof stepDiagnosticsParameters>;
	},

	async execute(_toolCallId, params, signal, onUpdate, ctx) {
		const tailLines = params.tailLines === undefined ? "200" : String(params.tailLines);
		const command = ["bash", "-c", stepDiagnosticsScript, "step_diagnostics", String(params.step), tailLines]
			.map(shellQuote)
			.join(" ");
		const { result, isError } = await ctx.executeTool("bash", { command }, { signal, onUpdate });
		return { content: result.content, details: result.details, isError };
	},
});

export default function (pi: ExtensionAPI) {
	pi.registerTool(stepDiagnosticsTool);
}
