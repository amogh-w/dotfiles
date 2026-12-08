import { execFileSync, execSync } from "node:child_process";
import { mkdirSync, readFileSync, renameSync, writeFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";

const input = readFileSync(0, "utf8");
let limits = {};
try { limits = JSON.parse(input).rate_limits ?? {}; } catch {}
const { five_hour: five, seven_day: week } = limits;
if (five || week) {
  const dir = join(homedir(), ".claude", "statusline");
  const file = join(dir, ".usage-cache.json");
  const reading = {};
  if (week) Object.assign(reading, { sevenDay: Math.round(week.used_percentage), sevenDayResets: week.resets_at * 1000 });
  if (five) Object.assign(reading, { fiveHour: Math.round(five.used_percentage), fiveHourResets: five.resets_at * 1000 });
  try {
    mkdirSync(dir, { recursive: true });
    writeFileSync(`${file}.${process.pid}`, JSON.stringify(reading));
    renameSync(`${file}.${process.pid}`, file);
  } catch {}
}
try {
  const opts = { input, encoding: "utf8" };
  // On Windows npx is npx.cmd, which Node only launches through a shell.
  process.stdout.write(process.platform === "win32"
    ? execSync("npx -y ccstatusline@latest", opts)
    : execFileSync("npx", ["-y", "ccstatusline@latest"], opts));
} catch {}
