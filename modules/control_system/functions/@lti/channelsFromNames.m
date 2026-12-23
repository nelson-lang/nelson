%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function index = channelsFromNames(wanted, names, groups)
  % a name is the one of a channel or of a group of channels
  groups = lti.groupFields(groups);
  index = zeros(1, 0);
  for k = 1:numel(wanted)
    found = find(strcmp(names, wanted{k}));
    if isempty(found) && isfield(groups, wanted{k})
      found = groups.(wanted{k});
    end
    if isempty(found)
      error('Nelson:control_system:unknownChannel', 'The name "%s" does not match any channel.', wanted{k});
    end
    index = [index, reshape(found, 1, [])];
  end
end
%=============================================================================
