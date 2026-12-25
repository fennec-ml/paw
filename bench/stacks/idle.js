// What a server needs for connections on which nothing happens: node idle.js PORT PID HOW_MANY. The limit of open files has to allow them.
const net = require('net')
const fs = require('fs')

const [port, pid, many] = process.argv.slice(2).map(Number)
const sleep = ms => new Promise(go_on => setTimeout(go_on, ms))
const kilobytes = () => Number(/VmRSS:\s+(\d+)/.exec(fs.readFileSync(`/proc/${pid}/status`))[1])
const ticks = () => {
  const said = fs.readFileSync(`/proc/${pid}/stat`, 'utf8').replace(/.*\) /, '').split(' ')
  return Number(said[11]) + Number(said[12])
}

// one that has asked, and has its answer
const open = () =>
  new Promise((done, failed) => {
    const socket = net.connect(port, '127.0.0.1', () => socket.write('GET /plaintext HTTP/1.1\r\nHost: localhost\r\n\r\n'))
    socket.once('data', () => done(socket))
    socket.once('error', failed)
  })

const main = async () => {
  for (let i = 0; i < 50; i++) (await open()).destroy()
  await sleep(300)
  const before = kilobytes()
  for (let left = many; left > 0; left -= 100) await Promise.all(Array.from({ length: Math.min(left, 100) }, open))
  await sleep(1500)
  const after = kilobytes()
  const used = ticks()
  await sleep(5000)
  console.log(`${before} KB, and ${after} KB with ${many} connections: ${((after - before) / many).toFixed(1)} KB each. In 5 s of rest ${ticks() - used} ticks of processor`)
  process.exit()
}
main()
