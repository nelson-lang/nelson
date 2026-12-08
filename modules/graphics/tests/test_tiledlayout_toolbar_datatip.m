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
% tiledlayout exposes Toolbar with the casing of the reference; the former
% ToolBar spelling stays accepted but is not listed.
f = figure('Visible', 'off');
t = tiledlayout(f, 2, 2);
names = properties(t);
assert_istrue(any(strcmp(names, 'Toolbar')));
assert_isfalse(any(strcmp(names, 'ToolBar')));
assert_istrue(isempty(t.Toolbar));
assert_istrue(isempty(get(t, 'ToolBar')));
set(t, 'ToolBar', []);
assert_istrue(isempty(t.Toolbar));
delete(f);
%=============================================================================
% implicitfunctionsurface has a read-only DataTipTemplate like other series
f = figure('Visible', 'off');
h = fimplicit3(@(x, y, z) x.^2 + y.^2 + z.^2 - 1);
names = properties(h);
assert_istrue(any(strcmp(names, 'DataTipTemplate')));
d = h.DataTipTemplate;
assert_istrue(isgraphics(d) || isobject(d));
failed = false;
try
  h.DataTipTemplate = d;
catch
  failed = true;
end
assert_istrue(failed);
delete(f);
%=============================================================================
