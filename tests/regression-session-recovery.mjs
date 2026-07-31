import assert from "node:assert/strict";
import fs from "node:fs";
import vm from "node:vm";

const values = new Map();
const handlers = new Map();
const inputs = [];
let connected;

globalThis.localStorage = {
  getItem: key => values.get(key) ?? null,
  setItem: (key, value) => values.set(key, value),
  removeItem: key => values.delete(key)
};
globalThis.document = {
  addEventListener: (name, handler) => {
    if (name === "shiny:connected") connected = handler;
  }
};
globalThis.Shiny = {
  addCustomMessageHandler: (name, handler) => {
    assert.equal(handler.length, 1);
    handlers.set(name, handler);
  },
  setInputValue: (name, value) => inputs.push({name, value})
};

vm.runInThisContext(fs.readFileSync("www/recovery.js", "utf8"));
connected();
assert.equal(inputs.at(-1).value.available, false);

const payload = {
  version: 1,
  created_at: new Date().toISOString(),
  row_count: 3,
  data_json: "[]"
};
handlers.get("hfca-recovery-save")(payload);
assert.equal(inputs.at(-1).value.row_count, 3);

handlers.get("hfca-recovery-load")({});
assert.equal(inputs.at(-1).name, "recovery_restore");
assert.deepEqual(inputs.at(-1).value, payload);

handlers.get("hfca-recovery-clear")({});
assert.equal(inputs.at(-1).value.available, false);

console.log("Browser recovery lifecycle passed.");
