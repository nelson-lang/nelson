%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% left shift
assert_isequal(bitshift(uint8(1), 3), uint8(8));
assert_isequal(bitshift(int32(1), 4), int32(16));
assert_isequal(bitshift(5, 2), 20);
%=============================================================================
% right shift (arithmetic for signed, logical for unsigned)
assert_isequal(bitshift(int32(-8), -1), int32(-4));
assert_isequal(bitshift(uint8(255), -4), uint8(15));
%=============================================================================
% left shift truncates to the class width (wraps, does not saturate)
assert_isequal(bitshift(uint8(64), 2), uint8(0));
assert_isequal(bitshift(int8(64), 2), int8(0));
assert_isequal(bitshift(int32(1073741824), 2), int32(0));
%=============================================================================
% class is preserved; a shift larger than the width clears the value
assert_isequal(class(bitshift(int16(3), 1)), 'int16');
assert_isequal(bitshift(uint16(1), 20), uint16(0));
%=============================================================================
% right shifts beyond the width sign-fill even when the magnitude exceeds int32
largeNegative = {intmin('int32'), int64(-4294967296), int64(-4294967297), ...
  intmin('int64'), -2^63, -realmax, -realmax('single')};
for cls = {'int8', 'int16', 'int32', 'int64', 'uint8', 'uint16', 'uint32', 'uint64'}
  name = cls{1};
  if name(1) == 'i'
    values = [intmin(name), cast(-3, name), cast(0, name), intmax(name)];
    expected = cast([-1 -1 0 0], name);
  else
    values = [cast(0, name), cast(1, name), intmax(name)];
    expected = zeros(size(values), name);
  end
  for amount = largeNegative
    assert_isequal(bitshift(values, amount{1}), expected);
  end
end
counts = [int64(-1), int64(-4294967297), intmin('int64'), int64(0)];
assert_isequal(bitshift(int8([-3 -3 -3 -3]), counts), int8([-2 -1 -1 -3]));
assert_isequal(bitshift(uint8([3 3 3 3]), counts), uint8([1 0 0 3]));
%=============================================================================
% array value and array shift (element-wise, and scalar broadcast)
assert_isequal(bitshift(uint8([1 2 4]), [1 2 3]), uint8([2 8 32]));
assert_isequal(bitshift(uint8([1 2 4]), 1), uint8([2 4 8]));
%=============================================================================
% errors
assert_checkerror('bitshift(2.5, 1)', _('Double inputs must be nonnegative whole numbers less than 2^64.'));
%=============================================================================
