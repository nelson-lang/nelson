%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% ResizeFcn is the hidden older name of SizeChangedFcn on the figure and the
% containers: both names read and write the same callback.
f = figure('Visible', 'off');
assert_istrue(isprop(f, 'ResizeFcn'));
assert_isfalse(isfield(get(f), 'ResizeFcn'));
assert_isequal(f.ResizeFcn, '');
f.ResizeFcn = 'disp(1)';
assert_isequal(f.SizeChangedFcn, 'disp(1)');
f.SizeChangedFcn = @(src, evt) disp(2);
assert_isequal(class(f.ResizeFcn), 'function_handle');
set(f, 'resizefcn', '');
assert_isequal(f.SizeChangedFcn, '');
p = uipanel(f);
p.ResizeFcn = 'disp(3)';
assert_isequal(p.SizeChangedFcn, 'disp(3)');
tg = uitabgroup(f);
t = uitab(tg);
assert_istrue(isprop(t, 'ResizeFcn'));
assert_istrue(isprop(tg, 'ResizeFcn'));
assert_istrue(isprop(uibuttongroup(f), 'ResizeFcn'));
% an object without SizeChangedFcn has no ResizeFcn
assert_isfalse(isprop(axes(f), 'ResizeFcn'));
close(f);
%=============================================================================
