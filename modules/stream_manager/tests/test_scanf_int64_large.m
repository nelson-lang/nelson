%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% 64-bit conversions read the whole range, on every platform
asserts.isequal(sscanf('5000000000 -5000000000', '%ld'), int64([5000000000; -5000000000]));
asserts.isequal(sscanf('9223372036854775807 -9223372036854775808', '%ld'), [intmax('int64'); intmin('int64')]);
signedLimits = [intmax('int64'); intmin('int64')];
asserts.isequal(sscanf('9223372036854775808 -9223372036854775809', '%ld'), signedLimits);
asserts.isequal(sscanf('99999999999999999999 -99999999999999999999', '%ld'), signedLimits);
asserts.isequal(sscanf('0x8000000000000000 -0x8000000000000001', '%li'), signedLimits);
asserts.isequal(sscanf('0x100000000 040000000000 -5000000000', '%li'), int64([4294967296; 4294967296; -5000000000]));
asserts.isequal(sscanf('5000000000 18446744073709551615', '%lu'), [uint64(5000000000); intmax('uint64')]);
asserts.isequal(sscanf('-2 -99999999999999999999', '%lu'), [intmax('uint64') - 1; uint64(0)]);
asserts.isequal(sscanf('FFFFFFFFFF 0x100000000', '%lx'), uint64([1099511627775; 4294967296]));
asserts.isequal(sscanf('7777777777777', '%lo'), uint64(549755813887));
asserts.isequal(sscanf('500000000012', '%12ld'), int64(500000000012));
asserts.isequal(sscanf('5000000000 6000000000', '%*ld %ld'), int64(6000000000));
%=============================================================================
f = [tempname() '.txt'];
fid = fopen(f, 'w');
fwrite(fid, '5000000000 -5000000000 9223372036854775808 -99999999999999999999');
fclose(fid);
fid = fopen(f, 'r');
R = fscanf(fid, '%ld');
fclose(fid);
asserts.isequal(R, [int64([5000000000; -5000000000]); signedLimits]);
fid = fopen(f, 'r');
R = fscanf(fid, '%lu', 1);
fclose(fid);
asserts.isequal(R, uint64(5000000000));
delete(f);
%=============================================================================
