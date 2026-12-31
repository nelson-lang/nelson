//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { test, expect, type Page } from '@playwright/test';
import http from 'node:http';
import type { AddressInfo, Socket } from 'node:net';
import { runLine } from './helpers';
//=============================================================================
// Nelson web server behind a gateway (nelson-cloud): the browser only talks to
// a reverse proxy, which rewrites the port written in webui.js. Covers what a
// gateway relies on, and NFlow, which has no window of its own in this mode.
//=============================================================================
// The line of webui.js a gateway rewrites: changing its shape breaks gateways.
const WEBUI_ADDRESS = /secure: (?:false|true|!0|!1), token: (\d+), port: \d+,/;
//=============================================================================
async function startGateway(targetPort: number) {
  const sockets = new Set<Socket>();
  let port = 0;
  let rewritten = false;
  const forward = (req: http.IncomingMessage) => ({
    host: 'localhost',
    port: targetPort,
    method: req.method,
    path: req.url,
    headers: req.headers,
    agent: false as const,
  });
  const server = http.createServer((req, res) => {
    const script = req.url?.split('?')[0] === '/webui.js';
    const upstream = http.request(forward(req), (response) => {
      if (!script) {
        res.writeHead(response.statusCode ?? 502, response.headers);
        response.pipe(res);
        return;
      }
      const chunks: Buffer[] = [];
      response.on('data', (chunk: Buffer) => chunks.push(chunk));
      response.on('end', () => {
        const original = Buffer.concat(chunks).toString('utf8');
        rewritten ||= WEBUI_ADDRESS.test(original);
        const body = original.replace(
          WEBUI_ADDRESS,
          (_, token) => `secure: false, token: ${token}, port: ${port},`
        );
        const headers = { ...response.headers, 'content-length': `${Buffer.byteLength(body)}` };
        delete headers['transfer-encoding'];
        res.writeHead(response.statusCode ?? 502, headers);
        res.end(body);
      });
    });
    upstream.on('error', () => res.destroy());
    req.pipe(upstream);
  });
  server.on('connection', (socket) => {
    sockets.add(socket);
    socket.on('close', () => sockets.delete(socket));
  });
  server.on('upgrade', (req, socket, head) => {
    const upstream = http.request(forward(req));
    upstream.on('upgrade', (response, remote, remoteHead) => {
      const lines = [`HTTP/1.1 101 ${response.statusMessage}`];
      for (let i = 0; i < response.rawHeaders.length; i += 2) {
        lines.push(`${response.rawHeaders[i]}: ${response.rawHeaders[i + 1]}`);
      }
      socket.write(`${lines.join('\r\n')}\r\n\r\n`);
      socket.write(remoteHead);
      remote.write(head);
      remote.on('error', () => socket.destroy());
      socket.on('error', () => remote.destroy());
      remote.on('close', () => socket.destroy());
      socket.on('close', () => remote.destroy());
      socket.pipe(remote).pipe(socket);
    });
    upstream.on('error', () => socket.destroy());
    upstream.end();
  });
  await new Promise<void>((resolve) => server.listen(0, '127.0.0.1', resolve));
  port = (server.address() as AddressInfo).port;
  return {
    url: `http://127.0.0.1:${port}/`,
    addressRewritten: () => rewritten,
    close: () => {
      sockets.forEach((socket) => socket.destroy());
      server.close();
    },
  };
}
//=============================================================================
async function nflowRpc(page: Page, method: string, params: object = {}) {
  return page.evaluate(
    async ({ method, params }) => {
      const webui = (
        window as unknown as { webui: { call(name: string, data: string): Promise<string> } }
      ).webui;
      const reply = JSON.parse(
        await webui.call('nflow_rpc', JSON.stringify({ id: 1, method, params }))
      );
      if (reply.error) throw new Error(reply.error.message);
      return typeof reply.result === 'string' ? JSON.parse(reply.result) : reply.result;
    },
    { method, params }
  );
}
//=============================================================================
// Constant 21 -> Gain 2 -> To Workspace
const MODEL = JSON.stringify({
  version: '1.0.0',
  format: 'nflow-3',
  name: 'gateway',
  runtime: 1,
  sampleTime: 0.1,
  blocks: [
    { id: 'c', type: 'Constant', x: 60, y: 200, params: { Value: 21 } },
    { id: 'g', type: 'Gain', x: 200, y: 200, params: { Gain: 2 } },
    {
      id: 'w',
      type: 'ToWorkspace',
      x: 340,
      y: 200,
      params: { VariableName: 'gateway_out', SaveFormat: 'Array', SampleTime: '-1' },
    },
  ],
  connections: [
    { from: 'c', to: 'g', fromIndex: 0, toIndex: 0 },
    { from: 'g', to: 'w', fromIndex: 0, toIndex: 0 },
  ],
});
//=============================================================================
test('real engine behind a gateway: desktop, NFlow page and simulation', async ({
  page,
  baseURL,
}) => {
  const gateway = await startGateway(Number(new URL(baseURL as string).port));
  try {
    const failures: string[] = [];
    page.context().on('response', (response) => {
      // the string library ships no script, in any mode
      const expected = /favicon\.ico|libraries\/string\/blocks\.js/.test(response.url());
      if (response.status() >= 400 && !expected) {
        failures.push(`${response.status()} ${response.url()}`);
      }
    });
    await page.goto(gateway.url);
    await page.getByRole('tab', { name: 'Command Window', exact: true }).click();
    const terminal = page.locator('.console-host').first();
    await expect(terminal).toContainText('connected: engine', { timeout: 60_000 });
    expect(gateway.addressRewritten()).toBe(true);

    const opened = page.waitForEvent('popup');
    await page.getByRole('button', { name: 'NFlow', exact: true }).click();
    const nflow = await opened;
    await expect(nflow).toHaveURL(`${gateway.url}nflow/nflow.html`);
    await expect(nflow.getByText('Constant', { exact: true }).first()).toBeVisible({
      timeout: 60_000,
    });
    expect(await nflowRpc(nflow, 'nflow.host.mode')).toMatchObject({ mode: 'web' });

    const run = await nflowRpc(nflow, 'nflow.sim.run', { diagramJson: MODEL, async: true });
    await expect
      .poll(async () => (await nflowRpc(nflow, 'nflow.sim.poll', { runId: run.runId })).status, {
        timeout: 60_000,
      })
      .toBe('complete');
    // the simulation wrote in the workspace of the desktop
    await page.bringToFront();
    await runLine(page, "disp(['gateway=', int2str(max(gateway_out(:)))])");
    await expect(terminal).toContainText('gateway=42', { timeout: 30_000 });
    expect(failures).toEqual([]);
  } finally {
    gateway.close();
  }
});
//=============================================================================
