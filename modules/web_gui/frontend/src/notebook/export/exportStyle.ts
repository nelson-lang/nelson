//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Stylesheet of the HTML and PDF exports: the notebook's light theme, frozen controls, print rules.
export const EXPORT_CSS = `
:root{--bg:#ffffff;--bg-alt:#f3f3f3;--fg:#1f1f1f;--fg-dim:#6a6a6a;--border:#d4d4d4;--accent:#0072bd;--accent-fg:#ffffff;--selection:#add6ff}
*{box-sizing:border-box}
body{font-family:'Segoe UI',system-ui,-apple-system,sans-serif;font-size:15px;max-width:860px;margin:32px auto;padding:0 24px;color:var(--fg);background:var(--bg);line-height:1.55}
h1{font-size:28px;margin:0.6em 0 0.4em}
h2{font-size:21px;border-top:1px solid var(--border);padding-top:10px;margin:1.4em 0 0.5em}
h3{font-size:17px}h4,h5,h6{font-size:15px}
p{margin:0.5em 0}
a{color:var(--accent)}
code{font-family:Consolas,'Cascadia Mono',monospace;font-size:0.92em;background:var(--bg-alt);border-radius:3px;padding:0 3px}
blockquote{margin:0.6em 0;padding:2px 12px;border-left:3px solid var(--border);color:var(--fg-dim)}
ul,ol{margin:0.4em 0;padding-left:1.6em}
ul.x-checklist{list-style:none;padding-left:0.4em}
ul.x-checklist li::before{content:'\\2610';margin-right:6px}
ul.x-checklist li.is-done::before{content:'\\2611'}
ul.x-checklist li.is-done{color:var(--fg-dim);text-decoration:line-through}
table.x-table{border-collapse:collapse;margin:10px 0}
table.x-table td,table.x-table th{border:1px solid var(--border);padding:4px 9px;text-align:left;vertical-align:top}
table.x-table th{background:var(--bg-alt);font-weight:600}
.x-cell{margin:12px 0}
pre{margin:0;white-space:pre-wrap;word-break:break-word;font-family:Consolas,'Cascadia Mono',monospace;font-size:12.5px;line-height:1.5}
pre.x-code{background:var(--bg-alt);border:1px solid var(--border);border-radius:4px;padding:9px 12px}
pre.x-code-block{background:var(--bg-alt);border:1px solid var(--border);border-radius:4px;padding:9px 12px}
.x-result{margin-top:4px;padding:6px 12px;border-left:3px solid var(--border)}
.nls-error{color:#c4314b}
.x-figure{margin:6px 0;padding:6px;border:1px solid var(--border);border-radius:4px;display:inline-block;max-width:100%}
.x-figure img{display:block;max-width:100%;height:auto}
img.x-image{max-width:100%;height:auto}
.x-caption{font-size:13px;color:var(--fg-dim);margin-top:3px}
.x-equation{margin:12px 0;text-align:center;font-size:17px;overflow-x:auto}
.x-equation math{font-size:1.1em}
.nls-btn{display:inline-flex;align-items:center;gap:6px;min-height:28px;padding:0 10px;font-size:13px;line-height:1;white-space:nowrap;color:var(--fg);border:1px solid var(--border);border-radius:4px;background:var(--bg)}
.nls-btn-primary{color:var(--accent-fg);background:var(--accent);border-color:transparent}
.nls-statebtn.is-on{background:var(--accent);color:var(--accent-fg);border-color:transparent}
.nls-slider,.nls-control{margin:10px 0;padding:9px 12px 9px 13px;border:1px solid var(--border);border-left:3px solid var(--accent);border-radius:4px;background:var(--bg-alt);max-width:420px}
.nls-control{display:flex;align-items:center;gap:9px}
.nls-slider-head{display:flex;align-items:center;gap:9px;margin-bottom:9px}
.nls-control-label{font-weight:600;font-size:13px}
.nls-var-badge{font-family:Consolas,monospace;font-size:11px;color:var(--accent);background:var(--bg);border:1px solid var(--border);border-radius:3px;padding:1px 6px}
.nls-control .nls-var-badge{margin-right:auto}
.nls-slider-value{margin-left:auto;font-family:Consolas,monospace;font-size:13px;font-weight:600}
.nls-slider-scale{display:flex;justify-content:space-between;font-family:Consolas,monospace;font-size:10.5px;color:var(--fg-dim);margin-top:5px}
.nls-color-value,.nls-file-name{font-family:Consolas,monospace;font-size:12px;color:var(--fg-dim);white-space:nowrap;overflow:hidden;text-overflow:ellipsis;max-width:180px}
.nls-control-button{background:transparent;border:none;padding:4px 0;max-width:none}
.x-track{position:relative;height:4px;margin:6px 7px;border-radius:2px;background:#c8c8c8}
.x-fill{position:absolute;top:0;height:4px;border-radius:2px;background:var(--accent)}
.x-thumb{position:absolute;top:-6px;width:16px;height:16px;margin-left:-8px;border-radius:50%;background:var(--accent);border:2px solid var(--bg)}
.x-check{display:inline-flex;align-items:center;justify-content:center;width:16px;height:16px;border:1px solid #767676;border-radius:3px;background:var(--bg);color:var(--accent-fg);font-size:12px;line-height:1}
.x-check.is-on{background:var(--accent);border-color:var(--accent)}
.x-field{display:inline-flex;align-items:center;gap:10px;min-width:90px;font-size:13px;padding:4px 7px;border:1px solid var(--border);border-radius:3px;background:var(--bg);color:var(--fg)}
.x-caret{margin-left:auto;color:var(--fg-dim);font-size:11px}
.x-swatch{display:inline-block;width:38px;height:22px;border:1px solid var(--border);border-radius:3px}
*{-webkit-print-color-adjust:exact;print-color-adjust:exact}
@page{margin:16mm 14mm}
@media print{
body{max-width:none;margin:0;padding:0;font-size:11pt}
h1,h2,h3,h4,h5,h6{break-after:avoid}
h2{border-top:none;padding-top:0}
.x-cell,.x-figure,.x-equation,.nls-slider,.nls-control,table.x-table,pre.x-code-block,blockquote{break-inside:avoid}
pre.x-code{break-inside:auto}
a{color:inherit;text-decoration:underline}
}
`;
//=============================================================================
