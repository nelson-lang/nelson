%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = clear_global_destroy_fixture(command)
  % r: global before, global after, value of the global seen by another function
  global destroyedValue otherValue
  destroyedValue = 5;
  otherValue = 1;
  r = {isglobal('destroyedValue'), [], []};
  switch command
    case 'name'
      clear global destroyedValue
    case 'all'
      clear global
    case 'clearvars'
      clearvars -global destroyedValue
    case 'callee'
      destroyInCallee();
  end
  destroyedValue = 6;
  r{2} = isglobal('destroyedValue');
  r{3} = readGlobal();
end
%=============================================================================
function destroyInCallee()
  clear global destroyedValue
end
%=============================================================================
function r = readGlobal()
  global destroyedValue
  r = destroyedValue;
end
%=============================================================================
