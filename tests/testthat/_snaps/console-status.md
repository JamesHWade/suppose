# the Tools window explains each status

    Code
      status_text(list(state = "missing"))
    Output
      Not installed. To use it, run pak::pak("github::posit-dev/mcp-console/r") in R, then open Tools again.
    Code
      status_text(list(state = "download"))
    Output
      Needs one download. Turning this on gets the mcp-console program with uv, which can take a minute.
      What the sandbox allows
      Reading: the files your account can read, except the usual places for keys. What code prints goes to your model provider.
      Writing: only new files, in a temporary folder and in one under .suppose/console in the working folder. Both are removed when the conversation closes.
      Network: none. A missing package is downloaded in a separate step.
      Your record: read-only copies of its data. Code cannot change the record.
    Code
      status_text(list(state = "download"), "console", folder)
    Output
      On. uv supplies the mcp-console program, so the sandbox was not tested here. If it cannot start, no code runs.
      What the sandbox allows
      Reading: the files your account can read, except the usual places for keys. What code prints goes to your model provider.
      Writing: only new files, in a temporary folder and in one under .suppose/console in the working folder. Both are removed when the conversation closes.
      Network: none. A missing package is downloaded in a separate step.
      Your record: read-only copies of its data. Code cannot change the record.
    Code
      status_text(ready)
    Output
      Ready. mcp-console 0.4.0 is installed, and its sandbox starts on this computer. This is the safer way to run code.
      What the sandbox allows
      Reading: the files your account can read, except the usual places for keys. What code prints goes to your model provider.
      Writing: only new files, in a temporary folder and in one under .suppose/console in the working folder. Both are removed when the conversation closes.
      Network: none. A missing package is downloaded in a separate step.
      Your record: read-only copies of its data. Code cannot change the record.
    Code
      status_text(list(state = "blocked", program = "/opt/mcp-console", reason = "bwrap: No permissions"))
    Output
      The sandbox does not start on this computer, so this tool cannot run code here. /opt/mcp-console said: bwrap: No permissions

---

    Code
      status_text(ready, c("r", "console"), folder)
    Output
      On. mcp-console 0.4.0 is installed, and its sandbox starts on this computer.
      Run R code is on too. It has no sandbox, and the model can choose either.
      This folder has its own Console settings. Suppose ignores them, because they can choose which programs to run.
      What the sandbox allows
      Reading: the files your account can read, except the usual places for keys. What code prints goes to your model provider.
      Writing: only new files, in a temporary folder and in one under .suppose/console in the working folder. Both are removed when the conversation closes.
      Network: none. A missing package is downloaded in a separate step.
      Your record: read-only copies of its data. Code cannot change the record.

