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
f = figure('Visible', 'off');
a = axes(f);
b = axes(f);
c = axes(f);
h = [a; b; c];
%=============================================================================
% a column of graphics objects turns into a row and back
r = h';
asserts.isequal(size(r), [1 3]);
asserts.istrue(r(1) == a && r(2) == b && r(3) == c);
asserts.isequal(class(r), class(h));
r = h.';
asserts.isequal(size(r), [1 3]);
asserts.istrue(isequal(r', h));
asserts.istrue(isequal(transpose(h), r));
asserts.istrue(isequal(ctranspose(h), r));
%=============================================================================
% a matrix of graphics objects
m = [a, b; c, a];
t = m';
asserts.isequal(size(t), [2 2]);
asserts.istrue(t(1, 2) == c && t(2, 1) == b && t(2, 2) == a);
t = permute(m, [2 1]);
asserts.istrue(isequal(t, m'));
p = permute(reshape([h; h], [3 1 2]), [3 1 2]);
asserts.isequal(size(p), [2 3]);
asserts.istrue(p(1, 2) == b && p(2, 3) == c);
asserts.isequal(class(p), class(h));
%=============================================================================
% the objects stay usable
set(h', 'Tag', 'turned');
asserts.isequal(get(c, 'Tag'), 'turned');
close(f);
%=============================================================================
