import { readFileSync } from "node:fs";
import { Type } from "@earendil-works/pi-ai";
import { defineTool, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import type { Static } from "typebox";

const stepShellScript = readFileSync(new URL("./step-shell.sh", import.meta.url), "utf8");
const stepInputsExpression = readFileSync(new URL("./step-inputs.nix", import.meta.url), "utf8");
const stepShellInvocationExample = '{"step":4242,"command":"pwd"}';
const stepShellParameters = Type.Object({
	step: Type.Integer({ minimum: 0, description: "Step id; the step may be one you have not applied yet" }),
	command: Type.String({ description: "Bash command to run in the step's build environment" }),
	timeout: Type.Optional(Type.Number({ description: "Timeout in seconds, including about 5 seconds of setup" })),
});

const shellQuote = (text: string) => `'${text.replaceAll("'", `'\\''`)}'`;

const stepShellTool = defineTool({
	name: "step_shell",
	label: "Step shell",
	description:
		`Run a bash command in a step's build environment, to check its script or SQL on small inputs before the user runs the step. The command runs in $HOME/steps/<step>/, laid out like the step's build directory: the step's srcFiles linked from the worktree, so your edits apply at once, each upstream step's output linked as <step id>/, and an empty out/. PATH holds the tools the step's build has: its interpreters with their packages, its Nix dependencies, coreutils, gawk, sed and grep. Files you add there persist between calls. It never builds an upstream step: when one has no output yet, it says so and runs nothing. Always pass step as a top-level JSON argument, for example ${stepShellInvocationExample}. Keep inputs small: do not run the full step body or multi-million-record samples.`,
	parameters: stepShellParameters,
	prepareArguments: (args) => {
		if (typeof args !== "object" || args === null || !("step" in args)) {
			throw new Error(`Missing required top-level "step" argument. Retry with step and command as separate top-level JSON properties, for example ${stepShellInvocationExample}.`);
		}
		return args as Static<typeof stepShellParameters>;
	},

	async execute(_toolCallId, params, signal, onUpdate, ctx) {
		const command = ["bash", "-c", stepShellScript, "step_shell", String(params.step), params.command, stepInputsExpression]
			.map(shellQuote)
			.join(" ");
		const bashParams = params.timeout === undefined ? { command } : { command, timeout: params.timeout };
		const { result, isError } = await ctx.executeTool("bash", bashParams, { signal, onUpdate });
		return { content: result.content, details: result.details, isError };
	},
});

export default function (pi: ExtensionAPI) {
	pi.registerTool(stepShellTool);
}
