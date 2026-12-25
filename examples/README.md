# Examples

Each file is a whole program. `dune exec examples/hello.exe` starts one, and then it is at <http://localhost:4000>. Those with hosts, `hosts` and `https`, are
behind it, at 4001 and so on.

| | |
|---|---|
| [hello](hello.ml) | the least there is |
| [tasks](tasks.ml) | an API of JSON that describes itself, and data that all cores share |
| [login](login.ml) | sessions, forms that no other site can send, and pages that only some may see |
| [upload](upload.ml) | files of any size, which go to the disk while they come in |
| [chat](chat.ml) | a websocket: what one says, all hear |
| [progress](progress.ml) | events for a page while something takes its time |
| [hosts](hosts.ml) | several apps behind one port, by the name that a visitor comes with |
| [https](https.ml) | certificates that come by themselves, or your own |
| [gateway](gateway.ml) | in front of another server: keys, limits, numbers, and one way to ask others |
