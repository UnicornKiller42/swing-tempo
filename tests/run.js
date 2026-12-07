// Compile with: cd tests && elm make TempoTest.elm --output=/tmp/tempo-test.js
const path = process.argv[2] || "/tmp/tempo-test.js";
const scope = { setTimeout, clearTimeout, console };
require("vm").runInNewContext(require("fs").readFileSync(path, "utf8"), scope);
const app = scope.Elm.TempoTest.init();
app.ports.report.subscribe((lines) => {
  lines.forEach((l) => console.log(l));
  const failed = lines.filter((l) => l.startsWith("FAIL")).length;
  console.log(`\n${lines.length - failed} passed, ${failed} failed`);
  process.exit(failed ? 1 : 0);
});
