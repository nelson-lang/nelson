%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Second level of fusion: reductions read a waiting expression where they run, and views
% (transpose, reshape, ranges, index vectors, flips, shifts, repetitions) are read where they are
% used, with no copy. Every result must be the one of the operations run one by one.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
rng(11);
h1 = rand(37, 29, 'single') * 2 - 1;
h2 = rand(29, 37, 'single') + 0.25;
hv = rand(37, 1, 'single');
hr = rand(1, 29, 'single');
hz = complex(rand(12, 9, 'single'), rand(12, 9, 'single'));
fusionBefore = nelson.gpu.internal.debug('fusion', false);
level2Before = nelson.gpu.internal.debug('fusion2', false);
%=============================================================================
expressions = { ...
  'sum(a .* a)', ...
  'sum(a .* a, 2)', ...
  'sum(sqrt(abs(a)) .* 2 + 1, 1)', ...
  'prod(a + 1.5)', ...
  'max(a - 0.5)', ...
  'min(a .* a, [], 2)', ...
  'mean(a .* 2 + 1)', ...
  'any(abs(a) > 0.99)', ...
  'all(a + 2 > 0)', ...
  'nnz(a > 0)', ...
  'var(a .* 3)', ...
  'std(a - 1)', ...
  'norm(a .* 2)', ...
  'sum(v .* v) + sum(r)', ...
  'a''  + b', ...
  'a.'' .* b + 1', ...
  'reshape(a, 29, 37) + b', ...
  'a(2:2:end, 5:20) .* 2', ...
  'a([3 1 2 9], :) + 1', ...
  'a(:, end:-1:1) - a', ...
  'flip(a, 1) + a', ...
  'fliplr(a) .* a', ...
  'circshift(a, [3 -2]) + a', ...
  'repmat(a(1:5, 1:4), 2, 3) + 1', ...
  'permute(a, [2 1]) + b', ...
  'a(5:20, :)'' * 2', ...
  'sqrt(abs(a(:, 3:9))'') + 1', ...
  'sum(a(:, 2:10), 2) .* 2', ...
  'a(:)'' + 1', ...
  'v + a(:, 1)', ...
  '(v + 1) + a', ...
  '(r * 3) .* a', ...
  'sin(v) + cos(r) + a', ...
  'z.'' + 1', ...
  'real(z(2:7, 3:5)) + imag(z(1:6, 1:3))', ...
  'a(3:10, 3:10) + a(11:18, 11:18)', ...
  'max(a(2:30, 2:20), [], 2)', ...
  'a(1:20, 1:15)(2:8, 3:7) + 1', ...
  'a(7, 3) + a(1:3, 1:3)', ...
  'double(a(2:6, :) > 0) .* 3' };
for k = 1:numel(expressions)
  results = cell(1, 2);
  for level2 = [false true]
    nelson.gpu.internal.debug('fusion', level2);
    nelson.gpu.internal.debug('fusion2', level2);
    a = gpuArray(h1);
    b = gpuArray(h2);
    v = gpuArray(hv);
    r = gpuArray(hr);
    z = gpuArray(hz);
    results{level2 + 1} = gather(eval(expressions{k}));
  end
  assert_isequal(size(results{2}), size(results{1}));
  assert_isequal(class(results{2}), class(results{1}));
  if islogical(results{1})
    assert_isequal(results{2}, results{1});
  else
    scale = max(1, max(abs(double(results{1}(:)))));
    assert_istrue(max(abs(double(results{2}(:)) - double(results{1}(:)))) <= 1e-5 * scale);
  end
end
%=============================================================================
nelson.gpu.internal.debug('fusion', true);
nelson.gpu.internal.debug('fusion2', true);
%=============================================================================
% a view keeps the values it had: the source is replaced afterwards
a = gpuArray(h1);
t = a.';
w = a(2:20, 3:9);
a(2, 3) = 100;
a(:, 1) = 0;
assert_isequal(gather(t), h1.');
assert_isequal(gather(w), h1(2:20, 3:9));
%=============================================================================
% the source is cleared before the view is read
a = gpuArray(h1);
t = flipud(a) + 1;
clear a;
assert_isapprox(gather(t), flipud(h1) + 1, 1e-6);
%=============================================================================
% a long chain of views
a = gpuArray(h1);
t = a;
host = h1;
for k = 1:12
  t = t.' + 1;
  host = host.' + 1;
end
assert_isapprox(gather(t), host, 1e-5);
%=============================================================================
% a reduction of a value used twice
a = gpuArray(h1);
e = a .* 2 + 1;
assert_istrue(abs(double(gather(sum(e(:)) + sum(e(:)))) - 2 * sum(sum(double(h1) * 2 + 1))) < 1e-2);
%=============================================================================
% a reshape shares the data, the result is still a separate value
a = gpuArray(h1);
q = reshape(a, 29, 37);
a(1, 1) = 55;
assert_isequal(gather(q), reshape(h1, 29, 37));
%=============================================================================
% empty and single element results
a = gpuArray(h1);
assert_isequal(size(gather(a(1:0, :) + 1)), [0 29]);
assert_isequal(gather(a(3, 4) + 1), h1(3, 4) + 1);
assert_isequal(gather(sum(a(:, 1:0) .* 2, 2)), zeros(37, 1, 'single'));
%=============================================================================
% a bad subscript is reported when the view is made
a = gpuArray(h1);
assert_checkerror('t = a(50, :) + 1;', _('Row index exceeds gpuArray dimensions.'));
%=============================================================================
% random numbers are drawn where they are used
n = 20000;
u = rand(n, 1, 'gpuArray');
h = gather(u);
assert_isequal(class(h), 'single');
assert_isequal(size(h), [n 1]);
assert_istrue(min(h) >= 0 && max(h) < 1);
assert_istrue(abs(mean(double(h)) - 0.5) < 0.02);
x = randn(n, 1, 'gpuArray');
h = gather(x);
assert_istrue(all(isfinite(h)));
assert_istrue(abs(mean(double(h))) < 0.05);
assert_istrue(abs(std(double(h)) - 1) < 0.05);
% a value used twice is one value
q = rand(1000, 1, 'gpuArray');
assert_isequal(gather(q - q), zeros(1000, 1, 'single'));
q = rand(1000, 1, 'gpuArray');
s = q + q;
assert_isequal(gather(s), 2 * gather(q));
% two draws are different
assert_isfalse(isequal(gather(rand(1000, 1, 'gpuArray')), gather(rand(1000, 1, 'gpuArray'))));
% a column of random numbers added to a matrix: every column gets the same values
a = gpuArray(ones(5, 4, 'single'));
m = gather(a + rand(5, 1, 'gpuArray'));
assert_istrue(all(all(m == repmat(m(:, 1), 1, 4))));
% a chain that draws at every step
S = ones(2000, 1, 'gpuArray');
for k = 1:5
  S = S .* exp(0.01 * randn(2000, 1, 'gpuArray'));
end
w = gather(S);
assert_istrue(all(isfinite(w)) && all(w > 0));
% empty and scalar draws
assert_isequal(size(gather(rand(0, 3, 'gpuArray') + 1)), [0 3]);
assert_isequal(size(gather(rand(1, 1, 'gpuArray'))), [1 1]);
%=============================================================================
% A(mask) = scalar runs on the device
h = single(rand(60, 40) * 2 - 1);
a = gpuArray(h);
b = a;
b(b > 0.5) = 0;
expected = h;
expected(expected > 0.5) = 0;
assert_isequal(gather(b), expected);
assert_isequal(gather(a), h);
b = a;
b(a < 0) = gpuArray(single(7));
expected = h;
expected(h < 0) = 7;
assert_isequal(gather(b), expected);
b = a;
mask = gpuArray(false(60, 40));
b(mask) = 3;
assert_isequal(gather(b), h);
% the class of the array is kept
q = gpuArray(int8([1 2 3 4 5 6]));
q(q > 3) = 100;
assert_isequal(class(gather(q)), 'int8');
assert_isequal(gather(q), int8([1 2 3 100 100 100]));
q = gpuArray(int8([1 2 3 4 5 6]));
q(q > 3) = 1000;
assert_isequal(gather(q), int8([1 2 3 127 127 127]));
% an assignment inside a chain
e = a .* 2;
e(e > 1) = 1;
expected = h * 2;
expected(expected > 1) = 1;
assert_isequal(gather(e + 1), expected + 1);
%=============================================================================
nelson.gpu.internal.debug('fusion2', level2Before);
nelson.gpu.internal.debug('fusion', fusionBefore);
%=============================================================================
