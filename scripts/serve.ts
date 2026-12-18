// Minimal static file server for end-to-end tests: node scripts/serve.ts <dir> <port>
import { createServer } from "node:http";
import { readFile } from "node:fs/promises";
import { extname, join, normalize, resolve } from "node:path";

const [dirArg, portArg] = process.argv.slice(2);
if (dirArg === undefined || portArg === undefined) {
  throw new Error("usage: node scripts/serve.ts <dir> <port>");
}
const root = resolve(dirArg);
const port = Number(portArg);

const types: Readonly<Record<string, string>> = {
  ".html": "text/html; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".css": "text/css; charset=utf-8",
};

createServer((request, response) => {
  const urlPath = new URL(request.url ?? "/", "http://localhost").pathname;
  const relative = normalize(
    urlPath.endsWith("/") ? `${urlPath}index.html` : urlPath,
  );
  const file = join(root, relative);
  if (!file.startsWith(root)) {
    response.writeHead(403).end();
    return;
  }
  readFile(file).then(
    (body) => {
      response
        .writeHead(200, {
          "content-type": types[extname(file)] ?? "application/octet-stream",
        })
        .end(body);
    },
    () => {
      response.writeHead(404).end();
    },
  );
}).listen(port, "127.0.0.1");
