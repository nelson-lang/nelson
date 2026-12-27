%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a 64-bit conversion keeps the last number when the text ends right after it
formats = {'%ld', '%li', '%lu', '%lx'};
expected = {int64([1; 2; 3]), int64([1; 2; 3]), uint64([1; 2; 3]), uint64([1; 2; 3])};
f = [tempname() '.txt'];
fid = fopen(f, 'w');
fwrite(fid, '1 2 3');
fclose(fid);
for k = 1:numel(formats)
  [R, count] = sscanf('1 2 3', formats{k});
  asserts.isequal(R, expected{k});
  asserts.isequal(count, 3);
  fid = fopen(f, 'r');
  [R, count] = fscanf(fid, formats{k});
  fclose(fid);
  asserts.isequal(R, expected{k});
  asserts.isequal(count, 3);
end
delete(f);
%=============================================================================
asserts.isequal(sscanf('42', '%ld'), int64(42));
asserts.isequal(sscanf('1 2 x', '%ld'), int64([1; 2]));
%=============================================================================
