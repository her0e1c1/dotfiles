#!/usr/bin/env node
// Checks that an MCP server on stdio completes the initialization handshake and lists its tools.
// Run it in the dev container: docker compose run --rm -q dev scripts/mcp-test.mjs
// It starts the Playwright test MCP server, or the command given as arguments, such as a stub.
// MCP_TEST_TIMEOUT_MS sets how long it waits for each response.
// It prints the tools/list result and exits 0, or exits 1 when the server fails to start, exits
// early, returns a JSON-RPC error, writes a line that is not JSON, or does not answer in time.
// Node runs it, because the Playwright image has Node but not jq.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";

const [command, ...args] =
  process.argv.length > 2
    ? process.argv.slice(2)
    : ["npx", "playwright", "run-test-mcp-server"];
const timeoutMs = Number(process.env.MCP_TEST_TIMEOUT_MS ?? 30000);

const server = spawn(command, args, { stdio: ["pipe", "pipe", "inherit"] });
server.on("error", (error) =>
  fail(`cannot start ${command}: ${error.message}`),
);
// A write to a server that has exited fails with EPIPE. The closed stdout reports that exit.
server.stdin.on("error", () => {});
const lines = createInterface({ input: server.stdout })[Symbol.asyncIterator]();

function fail(message) {
  console.error(`mcp-test: ${message}`);
  server.kill();
  process.exit(1);
}

function send(message) {
  server.stdin.write(`${JSON.stringify({ jsonrpc: "2.0", ...message })}\n`);
}

async function nextLine(id) {
  let timer;
  const timeout = new Promise((resolve) => {
    timer = setTimeout(resolve, timeoutMs);
  });
  const next = await Promise.race([lines.next(), timeout]);
  clearTimeout(timer);
  if (!next) fail(`no response to request ${id} within ${timeoutMs} ms`);
  if (next.done) fail(`server exited before it answered request ${id}`);
  return next.value;
}

// Sends a request and returns its result. Notifications and server requests are skipped, since
// only a message with this id and a result or an error answers it.
async function request(id, method, params = {}) {
  send({ id, method, params });
  for (;;) {
    const line = await nextLine(id);
    let message;
    try {
      message = JSON.parse(line);
    } catch {
      fail(`server wrote a line that is not JSON: ${line}`);
    }
    if (message.id !== id || !("result" in message || "error" in message))
      continue;
    if ("error" in message)
      fail(`${method} returned an error: ${JSON.stringify(message.error)}`);
    return message.result;
  }
}

await request(1, "initialize", {
  protocolVersion: "2025-06-18",
  capabilities: {},
  clientInfo: { name: "mcp-test", version: "0.1.0" },
});
send({ method: "notifications/initialized" });
const result = await request(2, "tools/list");
if (!Array.isArray(result?.tools))
  fail(`tools/list result has no tools array: ${JSON.stringify(result)}`);
console.log(JSON.stringify(result, null, 2));
server.kill();
