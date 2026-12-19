%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
dividends = reshape(single([7, -7, 11, -11]), [2, 1, 2]);
divisors = reshape([3, 5, -3, 3, 5, -3], [1, 3, 2]);
expectedRem = reshape(single([1, -1, 2, -2, 1, -1, 2, -2, 1, -1, 2, -2]), [2, 3, 2]);
expectedMod = reshape(single([1, 2, 2, 3, -2, -1, 2, 1, 1, 4, -1, -2]), [2, 3, 2]);
inputs = {{dividends, divisors(:, :, 1)}, ...
  {double(dividends), single(divisors)}, ...
  {dividends, single(divisors)}};

for k = 1:numel(inputs)
  operands = inputs{k};
  remainder = rem(operands{:});
  modulus = mod(operands{:});

  assert_isequal(class(remainder), 'single');
  assert_isequal(class(modulus), 'single');
  assert_isequal(remainder, expectedRem);
  assert_isequal(modulus, expectedMod);
end

empty = zeros(0, 1, 2, 'single');
row = [3, 5, -3];
remainder = rem(empty, row);
modulus = mod(empty, row);

assert_isequal(class(remainder), 'single');
assert_isequal(class(modulus), 'single');
assert_isequal(size(remainder), [0, 3, 2]);
assert_isequal(size(modulus), [0, 3, 2]);
%=============================================================================
