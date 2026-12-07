%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function diags = ssp_diag(diags, level, code, message, where)
  % Append a diagnostic {level, code, message, where} to a struct array.
  %   level is 'error', 'warning' or 'info'.
  if nargin < 5
    where = '';
  end
  d = struct('level', level, 'code', code, 'message', message, 'where', where);
  if isempty(diags)
    diags = d;
  else
    diags(end + 1) = d;
  end
end
%=============================================================================
