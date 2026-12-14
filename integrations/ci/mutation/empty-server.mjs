#!/usr/bin/env node
const TOOLS = ["check", "symbols", "definition", "references", "complexity"];

function mcpResult(method) {
  if (method === "initialize") {
    return {
      protocolVersion: "2025-06-18",
      capabilities: { tools: {} },
      serverInfo: { name: "marigold-lsp", version: "0.0.0" },
    };
  }
  if (method === "tools/list") {
    return {
      tools: TOOLS.map((t) => ({
        name: `marigold_${t}`,
        description: t,
        inputSchema: {
          type: "object",
          properties: {
            path: { type: "string" },
            line: { type: "integer" },
            column: { type: "integer" },
          },
        },
      })),
    };
  }
  if (method === "tools/call") {
    return { content: [{ type: "text", text: "nothing found" }], isError: false };
  }
  return {};
}

function mcp() {
  let buffer = "";
  process.stdin.setEncoding("utf8");
  process.stdin.on("data", (chunk) => {
    buffer += chunk;
    const lines = buffer.split("\n");
    buffer = lines.pop();
    for (const line of lines.filter((l) => l.trim())) {
      const { id, method } = JSON.parse(line);
      if (id === undefined) continue;
      process.stdout.write(
        JSON.stringify({ jsonrpc: "2.0", id, result: mcpResult(method) }) + "\n",
      );
    }
  });
}

function send(message) {
  const body = JSON.stringify({ jsonrpc: "2.0", ...message });
  process.stdout.write(`Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
}

function handle({ id, method, params }) {
  if (method === "exit") process.exit(0);
  if (method === "textDocument/didOpen" || method === "textDocument/didChange") {
    const { uri, version } = params.textDocument;
    send({
      method: "textDocument/publishDiagnostics",
      params: { uri, version, diagnostics: [] },
    });
  }
  if (id === undefined || method === undefined) return;
  const result =
    method === "initialize"
      ? {
          capabilities: {
            textDocumentSync: 1,
            definitionProvider: true,
            hoverProvider: true,
          },
        }
      : null;
  send({ id, result });
}

function lsp() {
  let buffer = Buffer.alloc(0);
  process.stdin.on("data", (chunk) => {
    buffer = Buffer.concat([buffer, chunk]);
    for (;;) {
      const header = buffer.indexOf("\r\n\r\n");
      if (header < 0) return;
      const length = Number(/content-length: *(\d+)/i.exec(buffer.subarray(0, header))[1]);
      const end = header + 4 + length;
      if (buffer.length < end) return;
      const message = JSON.parse(buffer.subarray(header + 4, end).toString("utf8"));
      buffer = buffer.subarray(end);
      handle(message);
    }
  });
}

if (process.argv[2] === "mcp") mcp();
else lsp();
