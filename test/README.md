# abapGit Testing

## Unit testing
Part of `/src/`

* Harmless, no changes to the system
* No network connectivity required

Run manually on ABAP system, or run locally on Node.js 22+ via `npm install && npm run unit`

Runs automatically for every push, not a required status check

## Integration Testing - Git Protocol

`ZCL_ABAPGIT_INTEGRATION_GIT`

Note that the integration tests are not installed on systems, edit in vscode or copy pasta

The tests run against [HitHub](https://github.com/larshp/hithub), `ZCL_ABAPGIT_HITHUB`. The commit
used is pinned in `test/hithub/package.json`. Start it in a separate terminal, it keeps running:

`cd test/hithub && npm run setup && npm start`

Then run the tests from the root folder:

`npm run integration`

The test for `ZCL_ABAPGIT_GITEA` is skipped in `test/abap_transpile.json`. To run it, remove the skip
and start Gitea with `cd test/gitea && npm install && npm run gitea`

## Integration Testing - UI

Run `npm run test:ui` for JavaScript action-dispatch regression tests using
mocked DOM and browser-history objects. These run in PR CI and cover hotkeys,
link hints, command palettes, and the submit navigation guard. They do not
replace testing in SAP GUI for Windows, SAP GUI for Java, and WebGUI.

Playwright, https://playwright.dev

todo, webpack and mocked git/repos?

## Integration Testing - Object Serialization

Ad-hoc via [https://github.com/abapGit/CI](abapGit/CI) tooling
