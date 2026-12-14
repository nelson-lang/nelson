%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Element-by-element operations can wait for a consumer and run as one kernel.
% Every result must be the one of the operations run one by one.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
rng(7);
h1 = rand(40, 30, 'single') * 4 - 2;
h2 = rand(40, 30, 'single') * 4 - 2;
h3 = rand(40, 30, 'single') + 0.5;
h4 = single(randi(9, 40, 30));
fusionBefore = nelson.gpu.internal.debug('fusion', false);
%=============================================================================
expressions = {...
  'a + b', ...
  '(a .* b + 1) ./ 2', ...
  'sqrt(c) + exp(-a) .* sin(b)', ...
  'abs(a - b) .^ 2 + c', ...
  'max(a, b) - min(a, b)', ...
  '(a > 0) & (b < 0.5)', ...
  'double(a > b) .* c', ...
  'a .* a + a', ...
  '-a + 3 * b - 2', ...
  'floor(a * 3) + ceil(b * 3)', ...
  'mod(d, 4) + rem(d, 3)', ...
  'a ./ c', ...
  'log(c) .* atan2(a, b)', ...
  'sqrt(a)', ...
  'sqrt(complex(a))', ...
  'a(:, 1:5) .* b(:, 1:5) + 1', ...
  'reshape(a + b, 30, 40) * 2', ...
  'sum(a .* b + 1)', ...
  'sum(sqrt(c) .* a, 2)', ...
  'a + b(1, :)', ...
  'a + b(:, 1)', ...
  'a(1, :) + b(:, 1)', ...
  '(a + b) .* (a - b)', ...
  'sin(a) + cos(a) + tan(a)', ...
  'e + 7', ...
  'e * e - e', ...
  'abs(complex(a, b) .* complex(b, a) + 1)', ...
  'real(complex(a, b) ./ complex(c, 1))', ...
  'imag(conj(complex(a, b)) .* complex(a, b) + complex(c))', ...
  'abs(sqrt(complex(a)) + exp(complex(b, a)))', ...
  'real(complex(a, b) + c) .* 2', ...
  '(complex(a, b) + 1i * c) == complex(a, b)', ...
  'abs(complex(a(:, 1:4), b(:, 1:4)) .* complex(c(1, 1:4), 1))', ...
  'real(complex(a) .* complex(b(1, :), c(1, :)))'};
for k = 1:numel(expressions)
  expression = expressions{k};
  results = cell(1, 2);
  for fusion = [false, true]
    nelson.gpu.internal.debug('fusion', fusion);
    a = gpuArray(h1);
    b = gpuArray(h2);
    c = gpuArray(h3);
    d = gpuArray(h4);
    e = gpuArray(single(2.5));
    try
      r = eval(expression);
      results{fusion + 1} = gather(r);
    catch ex
      nelson.gpu.internal.debug('fusion', fusionBefore);
      rethrow(ex);
    end
  end
  % one kernel may fuse a multiplication and an addition: one rounding instead of two
  assert_isequal(class(results{2}), class(results{1}));
  assert_isequal(isnan(results{2}), isnan(results{1}));
  keep = ~isnan(results{1});
  if islogical(results{1})
    assert_isequal(results{2}, results{1});
  else
    % fusing a multiply and an add rounds once instead of twice: the gap is a
    % few single-precision ulps, so pin it with an absolute floor as well, or a
    % value that is mathematically zero (e.g. the imaginary part of a real
    % product) fails a purely relative check against rounding noise
    assert_isapprox(results{2}(keep), results{1}(keep), 1e-5, 1e-5);
  end
end
%=============================================================================
% a long chain runs in pieces
nelson.gpu.internal.debug('fusion', true);
x = gpuArray(h3);
xh = h3;
for k = 1:60
  x = x * 1.01 + 0.01;
  xh = xh * 1.01 + 0.01;
end
assert_isapprox(gather(x), xh, 1e-5);
%=============================================================================
% more operands than a kernel can bind
terms = cell(1, 14);
total = zeros(40, 30, 'single');
for k = 1:14
  terms{k} = gpuArray(h1 * k);
  total = total + h1 * k;
end
sumOfAll = terms{1};
for k = 2:14
  sumOfAll = sumOfAll + terms{k};
end
assert_isapprox(gather(sumOfAll), total, 1e-5);
mixed = terms{1} .* terms{2} + terms{3} .* terms{4} + terms{5} .* terms{6} + terms{7} .* terms{8} ...
  + terms{9} .* terms{10} + terms{11} .* terms{12} + terms{13} .* terms{14};
expected = h1 .* (2 * h1) + (3 * h1) .* (4 * h1) + (5 * h1) .* (6 * h1) + (7 * h1) .* (8 * h1) ...
  + (9 * h1) .* (10 * h1) + (11 * h1) .* (12 * h1) + (13 * h1) .* (14 * h1);
assert_isapprox(gather(mixed), expected, 1e-5);
%=============================================================================
% what is known without running: size, class, type
a = gpuArray(h1);
r = (a + 1) .* 2;
assert_isequal(size(r), [40 30]);
assert_isequal(numel(r), 1200);
assert_isequal(class(r), 'gpuArray');
assert_isequal(underlyingType(r), 'single');
assert_istrue(isreal(r));
l = a > 0;
assert_isequal(underlyingType(l), 'logical');
assert_isequal(class(gather(l)), 'logical');
%=============================================================================
% the operands can go before the result is asked for
a = gpuArray(h1);
b = gpuArray(h2);
r = a .* b + 1;
clear a b
assert_isapprox(gather(r), h1 .* h2 + 1, 1e-5);
%=============================================================================
% a value used twice runs once and keeps its value
a = gpuArray(h1);
t = a * 3 + 1;
u = t * 2;
v = t - 5;
assert_isapprox(gather(u), (h1 * 3 + 1) * 2, 1e-5);
assert_isapprox(gather(v), (h1 * 3 + 1) - 5, 1e-5);
assert_isapprox(gather(t), h1 * 3 + 1, 1e-5);
%=============================================================================
% wait(gpuDevice) runs what is waiting; a read after it gives the same values
d = gpuDevice();
a = gpuArray(h1);
r = sqrt(abs(a)) + a;
wait(d);
assert_isapprox(gather(r), sqrt(abs(h1)) + h1, 1e-5);
%=============================================================================
% the errors of an operation come with the operation
a = gpuArray(rand(3, 4, 'single'));
b = gpuArray(rand(5, 4, 'single'));
assert_checkerror('r = a + b', _('Arrays have incompatible sizes for this operation.'));
c = gpuArray(rand(3, 4, 'single'));
assert_checkerror('r = int8(c) + uint8(c)', _('Integer types must match.'));
%=============================================================================
% integer classes saturate inside a chain
q = gpuArray(int8([100 -100 50 7]));
r = (q + q) - q;
assert_isequal(gather(r), (int8([100 -100 50 7]) + int8([100 -100 50 7])) - int8([100 -100 50 7]));
r = q + q;
assert_isequal(gather(r), int8([127 -128 100 14]));
%=============================================================================
% empty arrays
z = gpuArray(zeros(0, 3, 'single'));
assert_isequal(size(gather(z + 1)), [0 3]);
assert_isequal(size(gather(sqrt(z) .* 2)), [0 3]);
%=============================================================================
% a real input gives a real result: NaN outside the domain
v = gpuArray(single([-4 4]));
assert_istrue(isequaln(gather(sqrt(v) + 1), single([NaN 3])));
assert_isequal(gather(sqrt(complex(v)) + 1), single([1 + 2i, 3]));
%=============================================================================
nelson.gpu.internal.debug('fusion', fusionBefore);
%=============================================================================
