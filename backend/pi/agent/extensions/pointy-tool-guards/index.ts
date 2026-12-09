import net from "node:net";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

const socketPath = process.env.PI_GLOVEBOX_SOCKET;
const instructionsDir = process.env.POINTY_INSTRUCTIONS_DIR;
const nixEditTools = new Set(["write", "edit"]);
const nixRecordPattern = /(?:^|\/)(?:steps|projects)\/\d+\.nix$/;
const frameStdout = 1;
const frameExit = 2;
const frameFailure = 3;
const frameStderr = 4;

type GloveboxResult = { stdout: Buffer; stderr: Buffer; exitCode: number | null };

function runInGlovebox(argv: string[], cwd: string): Promise<GloveboxResult> {
	return new Promise((resolve, reject) => {
		if (!socketPath) {
			reject(new Error("PI_GLOVEBOX_SOCKET is not set"));
			return;
		}
		const socket = net.createConnection(socketPath);
		const stdout: Buffer[] = [];
		const stderr: Buffer[] = [];
		let received = Buffer.alloc(0);
		let exitCode: number | null | undefined;
		let failure: string | undefined;
		const timer = setTimeout(() => {
			socket.destroy(new Error("pi-glovebox: timed out"));
		}, 10000);

		socket.on("data", (chunk) => {
			received = Buffer.concat([received, chunk]);
			while (received.length >= 5 && received.length >= 5 + received.readUInt32BE(1)) {
				const length = received.readUInt32BE(1);
				const payload = received.subarray(5, 5 + length);
				if (received[0] === frameStdout) stdout.push(payload);
				else if (received[0] === frameStderr) stderr.push(payload);
				else if (received[0] === frameExit) exitCode = JSON.parse(payload.toString());
				else if (received[0] === frameFailure) failure = payload.toString();
				received = received.subarray(5 + length);
			}
		});
		socket.on("error", (error) => {
			clearTimeout(timer);
			reject(error);
		});
		socket.on("close", () => {
			clearTimeout(timer);
			if (failure !== undefined) reject(new Error(failure));
			else if (exitCode === undefined) reject(new Error("pi-glovebox: connection closed"));
			else resolve({ stdout: Buffer.concat(stdout), stderr: Buffer.concat(stderr), exitCode });
		});
		socket.write(`${JSON.stringify({ argv, cwd })}\n`);
	});
}

function resolveSkillPath(rawPath: string): string {
	const cleaned = rawPath.startsWith("@") ? rawPath.slice(1) : rawPath;
	if (!cleaned.startsWith("skill://")) return rawPath;
	const name = cleaned.slice("skill://".length).replace(/^\/+|\/+$/g, "");
	if (!name) return rawPath;
	const base = instructionsDir ? `${instructionsDir}/.pi/skills` : ".pi/skills";
	return `${base}/${name}/SKILL.md`;
}

function textFromContent(content: Array<{ type: string; text?: string }>): string {
	return content
		.filter((part) => part.type === "text" && typeof part.text === "string")
		.map((part) => part.text as string)
		.join("\n");
}

export default function (pi: ExtensionAPI) {
	pi.on("tool_call", (event) => {
		if (event.toolName !== "read") return undefined;
		const input = event.input as { path?: unknown };
		if (typeof input.path !== "string") return undefined;
		input.path = resolveSkillPath(input.path);
		return undefined;
	});

	pi.on("tool_result", async (event, ctx) => {
		if (event.toolName === "bash" && event.isError) {
			const errorText = textFromContent(event.content);
			if (errorText.includes("index.lock") && errorText.includes("Read-only file system")) {
				return {
					content: [
						...event.content,
						{
							type: "text",
							text: "Hint: git metadata is read-only and the backend commits allowlisted files automatically. Use path:.#... with nix eval so untracked files are visible without git add.",
						},
					],
				};
			}
			return undefined;
		}

		if (!event.isError && nixEditTools.has(event.toolName) && socketPath) {
			const input = event.input as { path?: unknown };
			if (typeof input.path !== "string" || !nixRecordPattern.test(input.path)) return undefined;
			try {
				const result = await runInGlovebox(["nix-instantiate", "--parse", "--", input.path], ctx.cwd);
				if (result.exitCode !== 0) {
					const diagnostics = (result.stderr.toString().trim() || result.stdout.toString().trim() || `exit code ${result.exitCode}`);
					return {
						isError: true,
						content: [
							...event.content,
							{ type: "text", text: `Nix syntax check failed for ${input.path}:\n${diagnostics}` },
						],
					};
				}
			} catch {
				return undefined;
			}
		}

		return undefined;
	});
}
