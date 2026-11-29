import assert from 'node:assert/strict'
import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { setTimeout as delay } from 'node:timers/promises'
import { chromium } from 'playwright'

// Set SHADER_STUDIO_URL to test an already-running server (e.g. `vite
// preview` for the production bundle) instead of spawning the dev server.
const externalUrl = process.env.SHADER_STUDIO_URL
const baseUrl = externalUrl ?? 'http://127.0.0.1:8000'
const server = externalUrl
  ? null
  : spawn(process.execPath, [
      'node_modules/vite/bin/vite.js',
      '--config',
      'web/vite.config.mjs',
      '--host',
      '127.0.0.1',
    ], {
      stdio: ['ignore', 'pipe', 'pipe'],
    })
let serverOutput = ''
server?.stdout.setEncoding('utf8').on('data', (chunk) => { serverOutput += chunk })
server?.stderr.setEncoding('utf8').on('data', (chunk) => { serverOutput += chunk })

let browser

try {
  let ready = false
  for (let attempt = 0; attempt < 120; attempt += 1) {
    if (server?.exitCode != null) throw new Error(`Vite exited early:\n${serverOutput}`)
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

  const modes = ['cube', 'lighting', 'procedural', 'fresnel', 'textured']
  for (const mode of modes) {
    await page.selectOption('#scene', mode)
    const first = await pixelAt(0.2)
    const second = await pixelAt(1.7)
    if (mode !== 'textured') {
      assert.notDeepEqual(second, first, `${mode} center pixel did not change with angle`)
    }
    if (mode === 'cube') {
      assert.notDeepEqual(first, [13, 13, 20, 255], 'WebGL2 cube did not cover the center pixel')
    }

    const webgpuFirst = await webgpuPixelAt(mode, 0.2)
    const webgpuSecond = await webgpuPixelAt(mode, 1.7)
    if (mode === 'cube') {
      assert.notDeepEqual(webgpuFirst, [13, 13, 20, 255], 'WebGPU cube did not cover the center pixel')
    }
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

  const sourcePanels = page.locator('.inspector .code-panel pre')
  assert.ok((await sourcePanels.count()) >= 4, 'expected vertex/fragment source for both backends')
  const sources = await page.locator('.inspector').first().innerText()
  assert.match(sources, /#version 300 es/, 'GLSL_ES source is not shown')
  assert.match(sources, /@vertex/, 'WGSL source is not shown')
  const reflection = await page.locator('.reflection').innerText()
  assert.match(reflection, /Attributes/, 'attribute reflection table is missing')
  assert.match(reflection, /Uniforms/, 'uniform reflection table is missing')
  assert.match(reflection, /\bmvp\b/, 'uniform metadata did not update for the selected scene')

  await page.selectOption('#scene', 'fresnel')
  const fresnelReflection = await page.locator('.reflection').innerText()
  assert.match(fresnelReflection, /u_rim_power/, 'Fresnel rim_power uniform missing from reflection')
  assert.match(fresnelReflection, /u_camera_pos/, 'Fresnel camera_pos uniform missing from reflection')
  const fresnelGl = await pixelAt(0.4)
  const fresnelGlRotated = await pixelAt(1.9)
  assert.notDeepEqual(fresnelGlRotated, fresnelGl, 'Fresnel center pixel did not change with angle')
  const fresnelGpu = await webgpuPixelAt('fresnel', 0.4)
  assert.notDeepEqual(fresnelGpu, [13, 13, 20, 255], 'WebGPU Fresnel did not cover the center pixel')

  await page.selectOption('#scene', 'cube')
  await page.selectOption('#backend', 'webgl')
  await page.waitForFunction(() => {
    const status = document.querySelector('#status')?.textContent ?? ''
    return status.includes('WebGL2 active') && status.includes('scene: cube')
  })
  const glCanvas = page.locator('#preview-webgl')
  const defaultView = await glCanvas.screenshot()
  const box = await glCanvas.boundingBox()
  assert.ok(box, 'WebGL preview canvas is not visible')
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2)
  await page.mouse.down()
  await page.mouse.move(box.x + box.width / 2 + 70, box.y + box.height / 2 + 30)
  await page.mouse.up()
  await page.waitForFunction(() =>
    document.querySelector('#status')?.textContent.includes('camera(yaw=0.70'))
  const orbitedView = await glCanvas.screenshot()
  assert.ok(!defaultView.equals(orbitedView), 'camera drag did not change the preview')
  await page.click('#reset-camera')
  await page.waitForFunction(() =>
    document.querySelector('#status')?.textContent.includes('camera(yaw=0.00 pitch=0.00 zoom=1.00'))
  const resetView = await glCanvas.screenshot()
  assert.ok(!orbitedView.equals(resetView), 'Reset Camera did not restore the preview orientation')

  await page.selectOption('#backend', 'webgpu')
  await page.waitForFunction(() =>
    document.querySelector('#status')?.textContent.includes('WebGPU preview active'))
  assert.equal(
    await page.locator('#preview-webgpu').evaluate((canvas) => getComputedStyle(canvas).display),
    'block',
    'WebGPU preview canvas is not visible after switching backends',
  )
  assert.equal(
    await page.locator('#preview-webgl').evaluate((canvas) => getComputedStyle(canvas).display),
    'none',
    'WebGL2 and WebGPU preview canvases must not be visible together',
  )
  await page.selectOption('#backend', 'webgl')
  await page.waitForFunction(() =>
    document.querySelector('#status')?.textContent.includes('WebGL2 active'))

  assert.deepEqual(errors, [], `browser console/runtime errors:\n${errors.join('\n')}`)
  console.log('Shader Studio controls and WebGL2/WebGPU scene rendering passed.')
} finally {
  await browser?.close()
  if (server && server.exitCode === null) {
    const exited = once(server, 'exit')
    server.kill('SIGTERM')
    await exited
  }
}
