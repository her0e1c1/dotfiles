#!/usr/bin/env node
// Checks that an MCP server on stdio completes the initialize handshake and lists its tools.
// Node runs it because the Playwright image has no jq: docker compose run --rm -q dev scripts/mcp-test.mjs
// Arguments replace the server command, so a stub can stand in for it.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";

const [command, ...args] =
  process.argv.length > 2
    ? process.argv.slice(2)
    : ["npx", "playwright", "run-test-mcp-server"];
const server = spawn(command, args, { stdio: ["pipe", "pipe", "inherit"] });
const send = (message) =>
  server.stdin.write(`${JSON.stringify({ jsonrpc: "2.0", ...message })}\n`);
const fail = (message) => {
  console.error(`mcp-test: ${message}`);
  server.kill();
  process.exit(1);
};

server.on("error", (error) =>
  fail(`cannot start ${command}: ${error.message}`),
);
setTimeout(() => fail("no answer within 30 s"), 30_000);
send({
  id: 1,
  method: "initialize",
  params: {
    protocolVersion: "2025-06-18",
    capabilities: {},
    clientInfo: { name: "mcp-test", version: "0.1.0" },
  },
});
for await (const line of createInterface({ input: server.stdout })) {
  const message = JSON.parse(line);
  if (message.error) fail(`server returned an error: ${line}`);
  // Skip notifications and requests from the server.
  if (!message.result) continue;
  if (message.id === 1) {
    send({ method: "notifications/initialized" });
    send({ id: 2, method: "tools/list" });
  } else if (message.id === 2) {
    console.log(JSON.stringify(message.result, null, 2));
    server.kill();
    process.exit(0);
  }
}
fail("server exited before it listed its tools");
