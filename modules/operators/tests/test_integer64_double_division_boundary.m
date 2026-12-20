%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Division distinguishes adjacent integers around the double precision limit.
limit = bitshift(uint64(1), 53);
nearLimit = [limit - uint64(1), limit, limit + uint64(1), limit + uint64(2)];
quotients = uint64([1801439850948198, 1801439850948198, 1801439850948199, 1801439850948199]);
asserts.isequal(nearLimit ./ 5, quotients);
asserts.isequal(5 .\ nearLimit, quotients);
asserts.isequal(-int64(nearLimit) ./ 5, -int64(quotients));
asserts.isequal(5 .\ -int64(nearLimit), -int64(quotients));
%=============================================================================
% A double numerator gives a tie only at the exact limit.
halfLimit = 2^52;
rounded = uint64([1, 1, 0, 0]);
asserts.isequal(halfLimit ./ nearLimit, rounded);
asserts.isequal(nearLimit .\ halfLimit, rounded);
asserts.isequal(halfLimit ./ -int64(nearLimit), -int64(rounded));
asserts.isequal(-int64(nearLimit) .\ halfLimit, -int64(rounded));
%=============================================================================
% Preserve signed zero, half-away-from-zero rounding and signed saturation.
small = int64([1, 3, -1, -3]);
asserts.isequal(small ./ 2, int64([1, 2, -1, -2]));
asserts.isequal(2 .\ small, int64([1, 2, -1, -2]));
asserts.isequal(0.5 ./ int64([1, -1]), int64([1, -1]));
asserts.isequal(int64([1, -1]) .\ 0.5, int64([1, -1]));
asserts.isequal(int64([1, -1, 0]) ./ -0.0, [intmin('int64'), intmax('int64'), int64(0)]);
asserts.isequal(-0.0 .\ int64([1, -1, 0]), [intmin('int64'), intmax('int64'), int64(0)]);
asserts.isequal(-0.0 ./ int64([1, -1]), int64([0, 0]));
asserts.isequal(int64([1, -1]) .\ -0.0, int64([0, 0]));
asserts.isequal(intmin('int64') ./ -1.0, intmax('int64'));
asserts.isequal(-1.0 .\ intmin('int64'), intmax('int64'));
%=============================================================================
