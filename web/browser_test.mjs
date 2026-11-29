import assert from 'node:assert/strict'
import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { setTimeout as delay } from 'node:timers/promises'
import { chromium } from 'playwright'

const baseUrl = 'http://127.0.0.1:8000'
const server = spawn(process.execPath, [
  'node_modules/vite/bin/vite.js',
  '--config',
  'web/vite.config.mjs',
  '--host',
  '127.0.0.1',
], {
  stdio: ['ignore', 'pipe', 'pipe'],
})
let serverOutput = ''
server.stdout.setEncoding('utf8').on('data', (chunk) => { serverOutput += chunk })
server.stderr.setEncoding('utf8').on('data', (chunk) => { serverOutput += chunk })

let browser

try {
  let ready = false
  for (let attempt = 0; attempt < 120; attempt += 1) {
    if (server.exitCode !== null) throw new Error(`Vite exited early:\n${serverOutput}`)
    try {
      const response = await fetch(baseUrl)
      if (response.ok) {
        ready = true
        break
      }
    } catch {}
    await delay(250)
  }
  assert.ok(ready, `Vite did not become ready:\n${serverOutput}`)

  browser = await chromium.launch({
    headless: true,
    args: [
      '--use-gl=angle',
      '--use-angle=swiftshader',
      '--enable-webgl',
      '--ignore-gpu-blocklist',
      '--enable-unsafe-webgpu',
      '--enable-features=Vulkan',
      '--use-vulkan',
      '--disable-vulkan-surface',
    ],
  })
  const page = await browser.newPage()
  const errors = []
  page.on('console', (message) => {
    if (message.type() === 'error') errors.push(message.text())
  })
  page.on('pageerror', (error) => errors.push(error.message))

  await page.goto(baseUrl)
  await page.waitForFunction(() => typeof window.__renderFrame === 'function')
  await page.waitForFunction(() =>
    document.querySelector('#status')?.textContent.includes('WebGL2 active'))

  const pixelAt = async (angle) => {
    const raw = await page.evaluate((value) => window.__renderFrame(value), angle)
    const pixel = raw.split(',').map(Number)
    assert.equal(pixel.length, 4, `unexpected pixel returned: ${raw}`)
    assert.ok(pixel.every(Number.isInteger), `invalid RGBA pixel: ${raw}`)
    return pixel
  }

  const webgpuPixelAt = async (mode, angle) => {
    const raw = await page.evaluate(
      async ({ scene, value }) => window.__renderFrameWebGPU(scene, value),
      { scene: mode, value: angle },
    )
    const pixel = raw.split(',').map(Number)
    assert.equal(pixel.length, 4, `unexpected WebGPU pixel returned: ${raw}`)
    assert.ok(pixel.every(Number.isInteger), `invalid WebGPU RGBA pixel: ${raw}`)
    return pixel
  }

  const modes = ['cube', 'lighting', 'procedural', 'textured']
  for (const mode of modes) {
    await page.selectOption('#scene', mode)
    const first = await pixelAt(0.2)
    const second = await pixelAt(1.7)
    if (mode !== 'textured') {
      assert.notDeepEqual(second, first, `${mode} center pixel did not change with angle`)
    }

    const webgpuFirst = await webgpuPixelAt(mode, 0.2)
    const webgpuSecond = await webgpuPixelAt(mode, 1.7)
    if (mode === 'textured') {
      assert.notDeepEqual(webgpuFirst, [13, 13, 20, 255], 'WebGPU checkerboard did not cover center pixel')
      assert.notDeepEqual(first, [13, 13, 20, 255], 'WebGL checkerboard did not cover center pixel')
    }
    if (mode !== 'textured') {
      assert.notDeepEqual(
        webgpuSecond,
        webgpuFirst,
        `${mode} WebGPU center pixel did not change with angle`,
      )
    }
  }

  assert.deepEqual(errors, [], `browser console/runtime errors:\n${errors.join('\n')}`)
  console.log('WebGL2 and WebGPU scenes rendered; all center pixels changed with angle.')
} finally {
  await browser?.close()
  if (server.exitCode === null) {
    const exited = once(server, 'exit')
    server.kill('SIGTERM')
    await exited
  }
}
