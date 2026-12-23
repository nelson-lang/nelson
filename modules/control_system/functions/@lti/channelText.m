%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = channelText(sys, name, value)
  % one text per input, output or state: unset names are read as empty texts
  if isempty(value) || (iscell(value) && all(cellfun('isempty', value(:))))
    value = repmat({''}, lti.channelCount(sys, name), 1);
  end
  value = value(:);
end
%=============================================================================
