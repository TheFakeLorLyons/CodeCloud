@echo off
rem Claude Code's stand-in for the VS Code drivers; see claude.cljs.
set "root=%~dp0..\..\..\.."
node "%root%\node_modules\nbb\cli.js" --classpath "%root%\test\e2e" "%root%\test\e2e\fixtures\agent\claude.cljs" %*
