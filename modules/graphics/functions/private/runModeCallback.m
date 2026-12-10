%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = runModeCallback(callback, source, event)
  % Runs a callback of a mode object: a function handle, or a cell whose first
  % element is the function and the others extra arguments. Returns what the
  % callback returns when asked for (a ButtonDownFilter).
  result = [];
  if isempty(callback)
    return;
  end
  args = {};
  if iscell(callback)
    args = callback(2:end);
    callback = callback{1};
  end
  if nargout > 0
    result = feval(callback, source, event, args{:});
  else
    feval(callback, source, event, args{:});
  end
end
%=============================================================================
