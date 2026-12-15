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
% An empty subset of a graphics array, or a graphics array emptied by
% deletion, keeps the class of its source.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
l = [line(ax, 1:2, 1:2), line(ax, 1:2, 2:3)];
s = l(1);
%=============================================================================
asserts.isequal(class(s([])), class(s));
asserts.isequal(size(s([])), [0 0]);
asserts.isequal(class(ax([])), class(ax));
asserts.isequal(class(ax(1, [])), class(ax));
asserts.isequal(size(ax(1, [])), [1 0]);
asserts.isequal(class(l([])), class(l));
asserts.isequal(class(l(false(1, 2))), class(l));
asserts.isequal(size(l(false(1, 2))), [1 0]);
%=============================================================================
g = s;
g(:) = [];
asserts.isequal(class(g), class(s));
asserts.isequal(size(g), [0 0]);
g = s;
g(1) = [];
asserts.isequal(class(g), class(s));
g = ax;
g(:, 1) = [];
asserts.isequal(class(g), class(ax));
asserts.isequal(size(g), [1 0]);
g = l;
g(:) = [];
asserts.isequal(class(g), class(l));
%=============================================================================
close(f);
%=============================================================================
