import { createApiClient } from "./apiClient.js";
import { closeAdapterSessions, createAdapterApp } from "./app.js";
import { loadConfig } from "./config.js";

const config = loadConfig();
const api = createApiClient(config);
const app = createAdapterApp(config, api);

const httpServer = app.listen(config.port, config.host, () => {
  console.log(`home-agents MCP adapter listening on http://${config.host}:${config.port}/mcp`);
});

function shutdown(): void {
  void closeAdapterSessions(app).finally(() => {
    httpServer.close(() => process.exit(0));
  });
  setTimeout(() => process.exit(1), 5000).unref();
}

process.on("SIGINT", shutdown);
process.on("SIGTERM", shutdown);
