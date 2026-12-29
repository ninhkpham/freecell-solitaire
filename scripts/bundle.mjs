// Bundles the compiled PureScript into dist/. With --serve, also hosts it.
import { cpSync, mkdirSync, rmSync } from "node:fs";
import { build, context } from "esbuild";

rmSync("dist", { recursive: true, force: true });
mkdirSync("dist");
cpSync("public", "dist", { recursive: true });
cpSync("assets/icon.svg", "dist/icon.svg");

const bundle = (module, outfile) => ({
  stdin: { contents: `import { main } from "./output/${module}/index.js"; main();`, resolveDir: "." },
  bundle: true,
  minify: true,
  outfile,
});

await Promise.all([build(bundle("Main", "dist/app.js")), build(bundle("Worker", "dist/worker.js"))]);

if (process.argv.includes("--serve")) {
  const server = await context({});
  const { port } = await server.serve({ servedir: "dist", host: "127.0.0.1", port: 8000 });
  console.log(`FreeCell is at http://localhost:${port}`);
}
