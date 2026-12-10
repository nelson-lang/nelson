%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
a = single([3 1 2; 9 5 7; 4 8 6]);
A = gpuArray(a);
tol = 1e-4;
%=============================================================================
% cumsum / cumprod (default dim = 1)
assert_isequal(gather(cumsum(A)), cumsum(a));
assert_isequal(gather(cumsum(A, 2)), cumsum(a, 2));
assert_isapprox(gather(cumprod(A)), cumprod(a), tol);
assert_isapprox(gather(cumprod(A, 2)), cumprod(a, 2), tol);
assert_istrue(isgpuarray(cumsum(A)));
assert_isequal(size(gather(cumsum(A))), [3 3]);
%=============================================================================
% cumsum on a vector
v = single([1 2 3 4 5]);
assert_isequal(gather(cumsum(gpuArray(v))), cumsum(v));
%=============================================================================
% sort (ascending default, dim 1)
assert_isequal(gather(sort(A)), sort(a));
assert_isequal(gather(sort(A, 2)), sort(a, 2));
assert_isequal(gather(sort(A, 'descend')), sort(a, 'descend'));
assert_isequal(gather(sort(A, 2, 'descend')), sort(a, 2, 'descend'));
assert_istrue(isgpuarray(sort(A)));
%=============================================================================
% sort with index output
[s, i] = sort(A);
[refs, refi] = sort(a);
assert_isequal(gather(s), refs);
assert_isequal(gather(i), single(refi));
%=============================================================================
% find (linear indices of non-zeros), device resident
m = single([0 3 0; 5 0 0]);
M = gpuArray(m);
assert_isequal(gather(find(M)), single(find(m)));
assert_istrue(isgpuarray(find(M)));
% row vector -> row result
rv = single([0 1 0 2 0]);
assert_isequal(gather(find(gpuArray(rv))), single(find(rv)));
%=============================================================================
% tiles sorted in shared memory, then larger merges: values and indices match the host, with
% NaN, both directions, strided lanes and lanes of every length around the tile sizes
rng(7);
for len = [5 31 32 33 511 512 513 1023 1024 1025 2048 3000]
  h = rand(len, 3, 'single');
  h(randi(len * 3, 1, 3)) = NaN;
  h(1:2:end) = round(h(1:2:end) * 4);
  for mode = {'ascend', 'descend'}
    [s1, i1] = sort(h, mode{1});
    [s2, i2] = sort(gpuArray(h), mode{1});
    assert_istrue(isequaln(gather(s2), s1));
    assert_isequal(double(gather(i2)), double(i1));
    [s1, i1] = sort(h', 2, mode{1});
    [s2, i2] = sort(gpuArray(h'), 2, mode{1});
    assert_istrue(isequaln(gather(s2), s1));
    assert_isequal(double(gather(i2)), double(i1));
  end
end
v = rand(1, 2^17, 'single');
[s1, i1] = sort(v);
[s2, i2] = sort(gpuArray(v));
assert_isequal(gather(s2), s1);
assert_isequal(double(gather(i2)), double(i1));
c = complex(rand(700, 1, 'single'), rand(700, 1, 'single'));
assert_isequal(gather(sort(gpuArray(c))), sort(c));
k = int32(randi([-50 50], 1500, 2));
assert_isequal(gather(sort(gpuArray(k), 'descend')), sort(k, 'descend'));
%=============================================================================
% contiguous lanes are scanned by tiles of 256 values: lengths around the tile size
for len = [63 64 255 256 257 1000 4096]
  h = rand(len, 4, 'single');
  assert_isapprox(gather(cumsum(gpuArray(h))), cumsum(h), 1e-5);
  assert_isequal(gather(cummax(gpuArray(h))), cummax(h));
  assert_isequal(gather(cummin(gpuArray(h))), cummin(h));
  p = 1 + h / len;
  assert_isapprox(double(gather(cumprod(gpuArray(p)))), cumprod(double(p)), 1e-4);
  z = complex(h, 1 - h);
  assert_isapprox(gather(cumsum(gpuArray(z))), cumsum(z), 1e-5);
end
%=============================================================================
