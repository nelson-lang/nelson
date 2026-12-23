%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = keepChannelMetadata(sys, outputs, inputs)
  % names, units, groups and delays of the kept outputs and inputs
  sys.InputName = keepElements(sys.InputName, inputs);
  sys.InputUnit = keepElements(sys.InputUnit, inputs);
  sys.InputDelay = keepElements(sys.InputDelay, inputs);
  sys.InputGroup = keepGroups(sys.InputGroup, inputs);
  sys.OutputName = keepElements(sys.OutputName, outputs);
  sys.OutputUnit = keepElements(sys.OutputUnit, outputs);
  sys.OutputDelay = keepElements(sys.OutputDelay, outputs);
  sys.OutputGroup = keepGroups(sys.OutputGroup, outputs);
  if isprop(sys, 'IODelay') && ~isscalar(sys.IODelay) && ~isempty(sys.IODelay)
    ioDelay = sys.IODelay;
    sys.IODelay = ioDelay(outputs, inputs);
  end
end
%=============================================================================
function value = keepElements(value, kept)
  isPerChannel = iscell(value) || (isnumeric(value) && ~isscalar(value));
  if isPerChannel && ~isempty(value)
    value = value(kept);
  end
end
%=============================================================================
function groups = keepGroups(groups, kept)
  if ~isstruct(groups)
    return
  end
  names = fieldnames(groups);
  for k = 1:numel(names)
    [isKept, position] = ismember(groups.(names{k}), kept);
    if any(isKept)
      groups.(names{k}) = position(isKept);
    else
      groups = rmfield(groups, names{k});
    end
  end
end
%=============================================================================
