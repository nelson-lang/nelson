%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = hasChannelDelay(sys)
  % internal delays of a state-space model are not included
  tf = any(sys.InputDelayValue(:) ~= 0) || any(sys.OutputDelayValue(:) ~= 0);
  if ~tf && ~isa(sys, 'ss')
    tf = any(sys.IODelayValue(:) ~= 0);
  end
end
%=============================================================================
