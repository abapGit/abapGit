// Fetches and builds HitHub at the commit pinned in package.json
import {execSync} from "node:child_process";
import {readFileSync} from "node:fs";

const {commit} = JSON.parse(readFileSync("package.json", "utf-8")).config;

const run = (command, cwd = "hithub") => execSync(command, {cwd, stdio: "inherit"});

run("git init --quiet hithub", ".");
run(`git fetch --quiet --depth 1 https://github.com/larshp/hithub.git ${commit}`);
run("git checkout --quiet --force FETCH_HEAD");
run("npm ci --no-audit --no-fund");
run("npm run transpile");
