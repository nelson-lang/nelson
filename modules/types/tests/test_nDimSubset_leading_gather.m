%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% A(mask, ...) and A(idx, ...) gather along the first dimension, and on a
% column vector A(sel, :) takes the linear path; results must match the
% element-wise definition and A(sel).
%=============================================================================
A = reshape(1:20, [5 4]);
asserts.isequal(A([4 1 3], :), [4 9 14 19; 1 6 11 16; 3 8 13 18]);
asserts.isequal(A([4 1 3], 2), [9; 6; 8]);
asserts.isequal(A([4 1 3], [4 2]), [19 9; 16 6; 18 8]);
asserts.isequal(A([2 2 5], end), [17; 17; 20]);
asserts.isequal(A(logical([1 0 1 0 1]), :), [1 6 11 16; 3 8 13 18; 5 10 15 20]);
asserts.isequal(A(logical([0 1 0 1 0])', 3), [12; 14]);
asserts.isequal(A(logical([1 0 1]), 1), [1; 3]);
%=============================================================================
% N-D: A(p, :, k), A(p, j, :), fewer subscripts than dimensions
C = reshape(1:60, [5 4 3]);
asserts.isequal(C([5 2], :, 2), [25 30 35 40; 22 27 32 37]);
asserts.isequal(C([5 2], 3, :), cat(3, [15; 12], [35; 32], [55; 52]));
asserts.isequal(C([3 1], :, [3 1]), cat(3, [43 48 53 58; 41 46 51 56], [3 8 13 18; 1 6 11 16]));
asserts.isequal(C([3 1], :), [3 8 13 18 23 28 33 38 43 48 53 58; 1 6 11 16 21 26 31 36 41 46 51 56]);
asserts.isequal(C([3 1], 7), [33; 31]);
asserts.isequal(size(C(logical([1 0 1 1 0]), :, :)), [3 4 3]);
asserts.isequal(C(logical([1 0 1 1 0]), :, :), C([1 3 4], :, :));
%=============================================================================
% cross-check with linear indexing on random data
M = rand(300, 7);
p = [17 300 1 42 42 299];
q = [7 1 3];
asserts.isequal(M(p, q), reshape(M(p' + (q - 1) * 300), numel(p), numel(q)));
mask = rand(300, 1) > 0.5;
asserts.isequal(M(mask, 4), M(find(mask) + 3 * 300));
asserts.isequal(M(mask, :), M(find(mask), :));
%=============================================================================
% classes
types = {'double', 'single', 'int8', 'uint8', 'int16', 'uint16', 'int32', 'uint32', 'int64', 'uint64'};
for t = 1:numel(types)
  B = cast(A, types{t});
  R = B([4 1], [1 3]);
  asserts.isequal(class(R), types{t});
  asserts.isequal(R, cast([4 14; 1 11], types{t}));
  R = B(logical([0 0 1 1 0]), :);
  asserts.isequal(class(R), types{t});
  asserts.isequal(R, cast([3 8 13 18; 4 9 14 19], types{t}));
end
L = mod(A, 3) == 0;
R = L([5 2], :);
asserts.istrue(islogical(R));
asserts.isequal(R, mod(A([5 2], :), 3) == 0);
CH = ['abcd'; 'efgh'; 'ijkl'];
asserts.isequal(CH([3 1], :), ['ijkl'; 'abcd']);
asserts.isequal(CH(logical([1 0 1]), 2:3), ['bc'; 'jk']);
asserts.isequal(class(CH([3 1], 2)), 'char');
Z = A + 1i * A;
asserts.isequal(Z([4 1], :), A([4 1], :) + 1i * A([4 1], :));
asserts.isequal(Z(logical([0 1 0 0 1]), 3), [12 + 12i; 15 + 15i]);
Z = single(Z);
R = Z([4 1], 2);
asserts.isequal(class(R), 'single');
asserts.isequal(R, single([9 + 9i; 6 + 6i]));
% a complex subset whose imaginary parts are all zero becomes real
Z = [1 + 2i, 5; 3, 7; 4 + 1i, 8];
R = Z([2 2], :);
asserts.isfalse(isreal(Z));
asserts.istrue(isreal(R));
asserts.isequal(R, [3 7; 3 7]);
%=============================================================================
% column vectors: A(sel, :) == A(sel), for every class and selection kind
x = (1:10)' * 3;
keep = true(10, 1);
keep(4) = false;
idx = [10 1 4 4 7];
asserts.isequal(x(keep, :), x(keep));
asserts.isequal(x(keep, 1), x(keep));
asserts.isequal(x(keep, :, 1), x(keep));
asserts.isequal(x(idx, :), x(idx'));
asserts.isequal(size(x(idx, :)), [5 1]);
asserts.isequal(size(x([1 2; 3 4], :)), [4 1]);
asserts.isequal(x([1 2; 3 4], :), [3; 9; 6; 12]);
asserts.isequal(size(x(logical([1 0; 1 1]), :)), [3 1]);
asserts.isequal(x(int8(idx), :), x(idx'));
asserts.isequal(x(uint32([2 9]), 1), [6; 27]);
types = [types, {'logical', 'char'}];
for t = 1:numel(types)
  y = cast(x, types{t});
  asserts.isequal(class(y(keep, :)), types{t});
  asserts.isequal(y(keep, :), y(keep));
  asserts.isequal(y(idx, :), y(idx'));
end
z = x + 1i;
asserts.isequal(z(keep, :), z(keep));
zs = single(z);
asserts.isequal(zs(idx, :), zs(idx'));
% empty selections
E = x(false(10, 1), :);
asserts.isequal(size(E), [0 1]);
asserts.isequal(class(E), 'double');
E = z(false(10, 1), :);
asserts.isequal(size(E), [0 1]);
asserts.istrue(isreal(E));
E = int16(x);
E = E(false(10, 1), :);
asserts.isequal(size(E), [0 1]);
asserts.isequal(class(E), 'int16');
asserts.isequal(size(x([], :)), [0 1]);
% the other subscript is not ':' or 1: N-D path
asserts.isequal(size(x(idx, [1 1])), [5 2]);
asserts.isequal(x(idx, [1 1]), [x(idx'), x(idx')]);
asserts.isequal(size(x(keep, [])), [9 0]);
% longer mask whose extra entries are false
asserts.isequal(x([keep; false], :), x(keep));
%=============================================================================
% errors
msg = _('Index exceeds array bounds.');
asserts.checkerror('A([1 6], :)', msg);
asserts.checkerror('A([1 6], 2)', msg);
asserts.checkerror('A(logical([1 0 0 0 0 1]), :)', msg);
asserts.checkerror('A([2 1], 5)', msg);
asserts.checkerror('C([2 1], :, 4)', msg);
asserts.checkerror('x([1 11], :)', msg);
asserts.checkerror('x([keep; true], :)', msg);
asserts.checkerror('x([1 2], 2)', msg);
asserts.checkerror('x(int8([1 11]), :)', msg);
asserts.checkerror('Z([2 1], 3)', msg);
asserts.checkerror('CH([4 1], :)', msg);
%=============================================================================
