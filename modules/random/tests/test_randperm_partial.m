%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% randperm(n, k) values from the reference. For n/4 <= k < n, the values are
% selected in increasing order (one uniform value each) and shuffled inside out
% (one more uniform value each); randperm(n, n) shuffles inside out (n - 1
% uniform values); for 4k < n, k uniform values. The next rand() checks the
% number of uniform values taken.
%=============================================================================
rng(3, 'twister');
asserts.isequal(randperm(12, 5), [9 3 10 2 8]);
asserts.isequal(rand(), 0.029876210878566956);
rng(3, 'twister');
asserts.isequal(randperm(12, 12), [12 9 5 2 11 6 7 4 8 1 3 10]);
asserts.isequal(rand(), 0.45683322439471108);
rng(3, 'twister');
asserts.isequal(randperm(12, 2), [7 8]);
asserts.isequal(rand(), 0.29090473891294433);
rng(3, 'twister');
asserts.isequal(randperm(12, 11), [4 7 6 1 10 9 2 11 5 8 3]);
asserts.isequal(rand(), 0.44045371767073949);
rng(3, 'philox');
asserts.isequal(randperm(12, 5), [8 12 7 1 5]);
asserts.isequal(rand(), 0.50944971006983619);
rng(3, 'philox');
asserts.isequal(randperm(12, 12), [9 1 11 4 6 3 12 5 10 2 8 7]);
asserts.isequal(rand(), 0.61980044456251204);
rng(3, 'philox');
asserts.isequal(randperm(12, 2), [3 10]);
asserts.isequal(rand(), 0.8425551639845098);
rng(3, 'philox');
asserts.isequal(randperm(12, 11), [12 5 3 8 2 1 10 11 7 6 4]);
asserts.isequal(rand(), 0.65315412609460921);
rng(3, 'threefry');
asserts.isequal(randperm(12, 5), [6 9 3 7 10]);
asserts.isequal(rand(), 0.4741852722960101);
rng(3, 'threefry');
asserts.isequal(randperm(12, 12), [5 10 6 7 9 12 4 2 1 3 11 8]);
asserts.isequal(rand(), 0.077764269618255541);
rng(3, 'threefry');
asserts.isequal(randperm(12, 2), [10 7]);
asserts.isequal(rand(), 0.75614567304346658);
rng(3, 'threefry');
asserts.isequal(randperm(12, 11), [8 11 1 12 5 9 7 6 2 4 3]);
asserts.isequal(rand(), 0.60989212058021391);
rng(3, 'combRecursive');
asserts.isequal(randperm(12, 5), [11 4 12 1 10]);
asserts.isequal(rand(), 0.46801752889563886);
rng(3, 'combRecursive');
asserts.isequal(randperm(12, 12), [2 9 5 8 4 12 7 10 1 3 6 11]);
asserts.isequal(rand(), 0.95595480496969965);
rng(3, 'combRecursive');
asserts.isequal(randperm(12, 2), [1 9]);
% The uniform output can differ by one ULP after conversion to double.
asserts.isapprox(rand(), 0.74443733498188502, eps);
rng(3, 'combRecursive');
asserts.isequal(randperm(12, 11), [12 10 6 8 11 7 1 9 2 4 5]);
asserts.isequal(rand(), 0.35891685560714992);
%=============================================================================
% Large requests: values are unique and taken in 1:n.
rng(1, 'philox');
for k = [0 1 1000 250000 999999 1000000]
  p = randperm(1000000, k);
  asserts.isequal(size(p), [1 k]);
  asserts.isequal(numel(unique(p)), k);
  asserts.istrue(all(p >= 1 & p <= 1000000));
end
p = randperm(300000);
asserts.isequal(sort(p), 1:300000);
%=============================================================================
% randperm(n) is the order of n uniform values.
rng(9, 'threefry');
u = rand(1, 200000);
rng(9, 'threefry');
[~, REF] = sort(u);
asserts.isequal(randperm(200000), REF);
%=============================================================================
% Inputs: any real numeric, logical or character scalar; negative n gives an
% empty row.
asserts.isequal(size(randperm('a')), [1 97]);
asserts.isequal(class(randperm(int8(5))), 'double');
asserts.isequal(sort(randperm(single(5))), 1:5);
asserts.isequal(randperm(true), 1);
asserts.isequal(sort(randperm(sparse(4))), 1:4);
asserts.isequal(randperm(int8(-3)), zeros(1, 0));
asserts.isequal(randperm([]), zeros(1, 0));
asserts.isequal(randperm(5, 0), zeros(1, 0));
asserts.isequal(randperm(0, 0), zeros(1, 0));
asserts.isequal(numel(randperm(2 ^ 52, 3)), 3);
%=============================================================================
asserts.checkerror('randperm(2.5)', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm([1 2])', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm(Inf)', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm(NaN)', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm(1 + 2i)', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm({5})', _('N must be a real finite integer scalar.'));
asserts.checkerror('randperm(2^53 + 2, 3)', _('N must be below 2^53.'));
asserts.checkerror('randperm(6, -1)', _('K must be a nonnegative integer scalar.'));
asserts.checkerror('randperm(6, 2.5)', _('K must be a nonnegative integer scalar.'));
asserts.checkerror('randperm(5, NaN)', _('K must be a nonnegative integer scalar.'));
asserts.checkerror('randperm(5, [])', _('K must be a nonnegative integer scalar.'));
asserts.checkerror('randperm(6, 7)', _('K cannot exceed N.'));
asserts.checkerror('randperm(0, 1)', _('K cannot exceed N.'));
asserts.checkerror('randperm(5, 2, 3)', _('Too many input arguments.'));
asserts.checkerror('[a, b] = randperm(5)', _('Too many output arguments.'));
%=============================================================================
