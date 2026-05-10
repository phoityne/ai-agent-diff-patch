@echo off

ai-agent-diff 01_old_pty-mcp-server-README.md 02_new_pty-mcp-server-README.md > 03_diff_result.txt

ai-agent-patch 01_old_pty-mcp-server-README.md 03_diff_result.txt > 04_patch_result.txt

ai-agent-diff 02_new_pty-mcp-server-README.md 04_patch_result.txt > 05_out.txt
