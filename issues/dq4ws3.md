pi bg-bash: race stress test.
`.pi/agent/extensions/bg-bash.ts` (commit 2d025f3) detaches running bash commands on a steering message.
Consult round `20261013-155214-a3cd` (sol, deepseek) asked for a test
driven by events, not elapsed time: a child prints READY and blocks on a
pipe; steer after READY, release the pipe, assert one answer and exactly
one bg-job-done; also a steer landing as the command exits and two
commands exiting together. Cost: a test script plus a few cents of model
calls; no build.
