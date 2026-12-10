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
% matrix product stays on the device
a = single(rand(64, 32));
b = single(rand(32, 48));
A = gpuArray(a);
B = gpuArray(b);
C = A * B;
assert_istrue(isgpuarray(C));
assert_isequal(size(C), [64 48]);
% accumulation order differs from BLAS: use a relative tolerance
assert_isapprox(gather(C), a * b, 1e-4);
%=============================================================================
% non-tile-aligned sizes
a2 = single(rand(17, 5));
b2 = single(rand(5, 23));
C2 = gpuArray(a2) * gpuArray(b2);
assert_isapprox(gather(C2), a2 * b2, 1e-4);
%=============================================================================
% scalar * matrix routes to elementwise
S = gpuArray(single(3)) * A;
assert_isapprox(gather(S), 3 * a, 1e-6);
%=============================================================================
% incompatible dimensions
G = gpuArray(single(rand(3, 4)));
H = gpuArray(single(rand(3, 4)));
assert_checkerror('G * H', _('Incorrect dimensions for matrix multiplication.'));
%=============================================================================
% integer * : a scalar operand gives a saturating scalar product keeping the
% class; two integer matrices are not allowed (as on the host)
assert_isequal(gather(gpuArray(int8(2)) * gpuArray(int8([1 2; 3 4]))), int8([2 4; 6 8]));
assert_isequal(gather(gpuArray(int8([50 100; 3 4])) * gpuArray(int8(2))), int8([100 127; 6 8]));
assert_isequal(underlyingType(gpuArray(int8(2)) * gpuArray(int8([1 2; 3 4]))), 'int8');
assert_isequal(gather(gpuArray(int32([1 2; 3 4])) * gpuArray(int32(3))), int32([3 6; 9 12]));
assert_checkerror('gpuArray(int8([1 2; 3 4])) * gpuArray(int8([1 0; 0 1]))', ...
  _('Integer matrix multiplication requires at least one scalar operand.'));
assert_checkerror('gpuArray(int32([1 2; 3 4])) * gpuArray(int32([1 0; 0 1]))', ...
  _('Integer matrix multiplication requires at least one scalar operand.'));
%=============================================================================
% sizes that do not fill the last block of rows, columns or products
sizes = [1 3 1; 3 1 5; 2 3 5; 5 7 3; 33 65 34; 4 4 4; 130 1 67; 1 300 1];
for s = 1:size(sizes, 1)
  x = single(rand(sizes(s, 1), sizes(s, 2))) - 0.5;
  y = single(rand(sizes(s, 2), sizes(s, 3))) - 0.5;
  assert_isapprox(gather(gpuArray(x) * gpuArray(y)), x * y, 1e-4);
end
% no column on the left, no row on the right: a zero matrix
Z = gpuArray(single(zeros(3, 0))) * gpuArray(single(zeros(0, 4)));
assert_isequal(gather(Z), single(zeros(3, 4)));
%=============================================================================
% large products: the kernel chosen for this device at the first one agrees with the host
rng(11);
for s = {[600 300 500], [1024 1024 1024], [700 257 1100]}
  d = s{1};
  A = rand(d(1), d(2), 'single');
  B = rand(d(2), d(3), 'single');
  reference = double(A) * double(B);
  C = double(gather(gpuArray(A) * gpuArray(B)));
  assert_istrue(max(abs(C(:) - reference(:))) / max(abs(reference(:))) < 1e-5);
end
%=============================================================================
