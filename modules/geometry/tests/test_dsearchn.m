%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
p = [0 0; 1 0; 1 1; 0 1];
q = [0.25 0.25; 2 2];
[nearest, dist] = dsearchn(p, q);
asserts.isequal(nearest(1), 1);
asserts.isapprox(dist(1), sqrt(0.125), 1e-12);
%=============================================================================
% many queries give the same nearest points as one query at a time, ties keep the first point
p = [0 0; 2 0; 0 2; 2 2; 1 1];
q = [1 1; 1 0; 3 3; 0.5 0.5; -1 1];
[nearest, dist] = dsearchn(p, q);
asserts.isequal(nearest, [5; 1; 4; 1; 1]);
for k = 1:size(q, 1)
  [n1, d1] = dsearchn(p, q(k, :));
  asserts.isequal([nearest(k), dist(k)], [n1, d1]);
end
t = delaunayn(p);
[nearest, dist] = dsearchn(p, t, q, -1);
asserts.isequal(nearest, [5; 1; -1; 1; -1]);
asserts.istrue(all(isnan(dist([3, 5]))));
%=============================================================================
