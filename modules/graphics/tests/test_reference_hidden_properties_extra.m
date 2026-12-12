%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Properties kept hidden by the reference: get(h) does not list them, isprop,
% get and set still work.
f = figure('Visible', 'off');
assert_istrue(isprop(f, 'SelectionHighlight'));
assert_isfalse(any(strcmp(fieldnames(get(f)), 'SelectionHighlight')));
assert_istrue(f.SelectionHighlight == 'on');
f.SelectionHighlight = 'off';
assert_istrue(f.SelectionHighlight == 'off');
%=============================================================================
p = uipanel(f);
g = uibuttongroup(f);
h = {p, g};
for k = 1:numel(h)
  assert_istrue(isprop(h{k}, 'ShadowColor'));
  assert_isfalse(any(strcmp(fieldnames(get(h{k})), 'ShadowColor')));
  assert_isequal(h{k}.ShadowColor, [0.7 0.7 0.7]);
  set(h{k}, 'ShadowColor', [1 0 0]);
  assert_isequal(h{k}.ShadowColor, [1 0 0]);
end
%=============================================================================
ax = axes(figure('Visible', 'off'));
bubblechart(ax, 1:3, 1:3, 1:3);
bl = bubblelegend(ax);
assert_istrue(isprop(bl, 'FontSizeMode'));
assert_isfalse(any(strcmp(fieldnames(get(bl)), 'FontSizeMode')));
assert_isequal(bl.FontSizeMode, 'auto');
%=============================================================================
close all
%=============================================================================
