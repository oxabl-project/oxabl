// A test driver for the e2e scenarios, loaded next to the extension under test
// (`--extensionDevelopmentPath`). A scenario cannot call `vscode.lm.invokeTool`
// from outside the extension host, so this extension does it for the scenario:
// it reads `<id>.request.json` files from the directory in OXABL_E2E_REQUESTS and
// writes `<id>.response.json` beside them. It holds no oxabl logic: the tools
// under test are the ones the packaged VSIX registers.
const fs = require("node:fs");
const path = require("node:path");
const vscode = require("vscode");

async function answer(request) {
  if (request.op === "list") {
    return {
      tools: vscode.lm.tools
        .filter((tool) => tool.name.startsWith("oxabl_"))
        .map(({ name, description, inputSchema, tags }) => ({ name, description, inputSchema, tags })),
    };
  }
  // `cancelAfterMs` cancels the call after that long, as an agent that gives up on a tool does.
  const source = new vscode.CancellationTokenSource();
  if (request.cancelAfterMs !== undefined) {
    setTimeout(() => source.cancel(), request.cancelAfterMs);
  }
  const result = await vscode.lm.invokeTool(request.name, { input: request.input, toolInvocationToken: undefined }, source.token);
  return {
    text: result.content.map((part) => (part instanceof vscode.LanguageModelTextPart ? part.value : "")).join(""),
    parts: result.content.length,
  };
}

exports.activate = async (context) => {
  const dir = process.env.OXABL_E2E_REQUESTS;
  if (!dir) {
    return;
  }
  // A tool that asks for a confirmation (`oxabl_build`) waits for a person when it is invoked here.
  // This key is VS Code's own switch for tests of the tool API: with the setting
  // `chat.tools.global.autoApprove` it approves every call, so the scenario can run the tool.
  await vscode.commands.executeCommand("setContext", "vscode.chat.tools.global.autoApprove.testMode", true);
  fs.mkdirSync(dir, { recursive: true });
  const seen = new Set();
  const timer = setInterval(() => {
    for (const file of fs.readdirSync(dir)) {
      if (!file.endsWith(".request.json") || seen.has(file)) {
        continue;
      }
      seen.add(file);
      const id = file.slice(0, -".request.json".length);
      const write = (value) => {
        const target = path.join(dir, `${id}.response.json`);
        fs.writeFileSync(`${target}.tmp`, JSON.stringify(value));
        fs.renameSync(`${target}.tmp`, target);
      };
      answer(JSON.parse(fs.readFileSync(path.join(dir, file), "utf8"))).then(write, (error) =>
        write({ error: error instanceof Error ? error.message : String(error) }),
      );
    }
  }, 100);
  context.subscriptions.push({ dispose: () => clearInterval(timer) });
};
