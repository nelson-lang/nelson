%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = clearDescription(sys)
  % name, notes and user data do not follow the result of an operation
  sys.NameValue = '';
  sys.NotesValue = [];
  sys.UserData = [];
end
%=============================================================================
