//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import { WasmNewsfeedService } from '../../src/wasm/wasmNewsfeed';
//=============================================================================
describe('WebAssembly newsfeed service', () => {
  it('routes the releases feed through the CORS-enabled releases API', async () => {
    const fetch = vi.fn<typeof globalThis.fetch>().mockResolvedValue(
      new Response(
        JSON.stringify([
          {
            name: 'Nelson 2.0',
            tag_name: '2.0.0',
            html_url: 'https://github.com/nelson-lang/nelson/releases/tag/2.0.0',
            published_at: '2026-09-27T10:00:00Z',
            body: 'Release notes',
          },
        ]),
        { status: 200, headers: { 'content-type': 'application/json' } }
      )
    );
    const service = new WasmNewsfeedService(fetch);

    await expect(
      service.list('https://github.com/nelson-lang/nelson/releases.atom')
    ).resolves.toEqual({
      feed: {
        title: 'Nelson releases',
        link: 'https://github.com/nelson-lang/nelson/releases',
        url: 'https://github.com/nelson-lang/nelson/releases.atom',
        items: [
          {
            title: 'Nelson 2.0',
            link: 'https://github.com/nelson-lang/nelson/releases/tag/2.0.0',
            date: '2026-09-27T10:00:00Z',
            summary: 'Release notes',
            image: '',
          },
        ],
      },
    });
    expect(String(fetch.mock.calls[0]?.[0])).toContain('api.github.com/repos/nelson-lang/nelson');
  });

  it('normalizes a CORS-enabled RSS feed', async () => {
    const source = `<?xml version="1.0"?>
      <rss version="2.0" xmlns:media="http://search.yahoo.com/mrss/">
        <channel><title>Portable feed</title><link>https://example.test/</link>
          <item><title>First item</title><link>https://example.test/first</link>
            <pubDate>Sun, 27 Sep 2026 10:00:00 GMT</pubDate>
            <description><![CDATA[<p>Summary</p>]]></description>
            <media:thumbnail url="https://example.test/image.png" width="320"/>
          </item>
        </channel>
      </rss>`;
    const fetch = vi
      .fn<typeof globalThis.fetch>()
      .mockResolvedValue(new Response(source, { status: 200 }));
    const service = new WasmNewsfeedService(fetch);

    const result = await service.list('https://example.test/feed.xml');
    expect(result.feed.title).toBe('Portable feed');
    expect(result.feed.items).toEqual([
      {
        title: 'First item',
        link: 'https://example.test/first',
        date: 'Sun, 27 Sep 2026 10:00:00 GMT',
        summary: '<p>Summary</p>',
        image: 'https://example.test/image.png',
      },
    ]);
  });

  it('reports the browser cross-origin requirement', async () => {
    const fetch = vi
      .fn<typeof globalThis.fetch>()
      .mockRejectedValue(new TypeError('Failed to fetch'));
    const service = new WasmNewsfeedService(fetch);

    await expect(service.list('https://example.test/feed.xml')).rejects.toThrow(
      'server must allow cross-origin browser access'
    );
  });

  it('normalizes Atom links, fallback text and images embedded in summaries', async () => {
    const source = `<?xml version="1.0"?>
      <feed xmlns="http://www.w3.org/2005/Atom">
        <title>Atom feed</title><link rel="self" href="https://example.test/self"/>
        <link href="https://example.test/home"/>
        <entry><link rel="self" href="https://example.test/entry.xml"/>
          <link href="https://example.test/entry"/><updated>2026-12-16</updated>
          <content><![CDATA[<img src="https://example.test/cover.png">Summary]]></content>
        </entry>
      </feed>`;
    const service = new WasmNewsfeedService(
      vi.fn<typeof globalThis.fetch>().mockResolvedValue(new Response(source, { status: 200 }))
    );

    await expect(service.list('https://example.test/atom.xml')).resolves.toEqual({
      feed: {
        title: 'Atom feed',
        link: 'https://example.test/home',
        url: 'https://example.test/atom.xml',
        items: [
          {
            title: '(no title)',
            link: 'https://example.test/entry',
            date: '2026-12-16',
            summary: '<img src="https://example.test/cover.png">Summary',
            image: 'https://example.test/cover.png',
          },
        ],
      },
    });
  });

  it('rejects invalid URLs, failed responses, invalid documents and oversized feeds', async () => {
    await expect(new WasmNewsfeedService(vi.fn()).list('file:///tmp/feed.xml')).rejects.toThrow(
      'Feed URL must use HTTP or HTTPS'
    );
    await expect(
      new WasmNewsfeedService(
        vi.fn<typeof globalThis.fetch>().mockResolvedValue(new Response('', { status: 503 }))
      ).list('https://example.test/feed.xml')
    ).rejects.toThrow('HTTP 503');
    await expect(
      new WasmNewsfeedService(
        vi
          .fn<typeof globalThis.fetch>()
          .mockResolvedValue(
            new Response('', { status: 200, headers: { 'content-length': '4194305' } })
          )
      ).list('https://example.test/feed.xml')
    ).rejects.toThrow('browser size limit');
    await expect(
      new WasmNewsfeedService(
        vi.fn<typeof globalThis.fetch>().mockResolvedValue(new Response('<root/>', { status: 200 }))
      ).list('https://example.test/feed.xml')
    ).rejects.toThrow('Unrecognized feed format');
  });

  it('reports malformed releases API responses', async () => {
    const response = vi
      .fn<typeof globalThis.fetch>()
      .mockResolvedValue(new Response(JSON.stringify({ releases: [] }), { status: 200 }));
    await expect(
      new WasmNewsfeedService(response).list('https://github.com/nelson-lang/nelson/releases.atom')
    ).rejects.toThrow('Invalid Nelson releases response');
  });
});
//=============================================================================
