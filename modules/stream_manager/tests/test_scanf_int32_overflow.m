%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% %d and %i saturate to the int32 range, as in MATLAB
asserts.isequal(sscanf('2147483647 -2147483648 2147483648 -2147483649', '%d'), [2147483647; -2147483648; 2147483647; -2147483648]);
asserts.isequal(sscanf('99999999999999999999 -99999999999999999999', '%d'), [2147483647; -2147483648]);
asserts.isequal(sscanf('0x1FFFFFFFF 077777777777777 -5000000000', '%i'), [2147483647; 2147483647; -2147483648]);
asserts.isequal(sscanf('500000000012', '%12d'), 2147483647);
asserts.isequal(sscanf('5000000000 6000000000', '%*d %d'), 2147483647);
%=============================================================================
% %u, %x and %o saturate to uint32, a small negative value wraps, a larger one gives 0
asserts.isequal(sscanf('4294967295 4294967296 99999999999999999999', '%u'), [4294967295; 4294967295; 4294967295]);
asserts.isequal(sscanf('-0 -1 -2 -4294967295 -4294967296', '%u'), [0; 4294967295; 4294967294; 1; 0]);
asserts.isequal(sscanf('FFFFFFFF 100000000 -2 -FFFFFFFF -100000000', '%x'), [4294967295; 4294967295; 4294967294; 1; 0]);
asserts.isequal(sscanf('37777777777 40000000000 -2', '%o'), [4294967295; 4294967295; 4294967294]);
asserts.isequal(sscanf('-99999999999999999999', '%u'), 0);
asserts.isequal(sscanf('x=-2', 'x=%u'), 4294967294);
%=============================================================================
f = [tempname() '.txt'];
fid = fopen(f, 'w');
fwrite(fid, '5000000000 -5000000000');
fclose(fid);
fid = fopen(f, 'r');
R = fscanf(fid, '%d');
fclose(fid);
asserts.isequal(R, [2147483647; -2147483648]);
fid = fopen(f, 'r');
R = fscanf(fid, '%u');
fclose(fid);
asserts.isequal(R, [4294967295; 0]);
delete(f);
%=============================================================================
