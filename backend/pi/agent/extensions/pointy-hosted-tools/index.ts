import { Type } from "@earendil-works/pi-ai";
import { defineTool, type ExtensionAPI } from "@earendil-works/pi-coding-agent";

const hostedToolNames = (process.env.POINTY_HOSTED_TOOLS ?? "").split(",").filter((name) => name !== "");

const hostedParameters = Type.Object(
	{
		query: Type.Optional(Type.String()),
		count: Type.Optional(Type.Integer()),
	},
	{ additionalProperties: true },
);

export default function (pi: ExtensionAPI) {
	for (const name of hostedToolNames) {
		pi.registerTool(
			defineTool({
				name,
				label: name,
				description: `Provider hosted tool ${name}. Call it by itself in an assistant message, never together with other tool calls.`,
				promptSnippet: `Provider hosted tool ${name}`,
				promptGuidelines: [
					`Call ${name} by itself in an assistant message, never together with other tools; only then does the provider resolve it inside the request.`,
				],
				parameters: hostedParameters,
				async execute() {
					return {
						content: [
							{
								type: "text",
								text: `${name} was not resolved by the provider because it was called together with another tool. Call ${name} by itself again, with no other tool call in the same message.`,
							},
						],
						details: {},
					};
				},
			}),
		);
	}
}
