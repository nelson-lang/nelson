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
  sys.InputNameValue = keepElements(sys.InputNameValue, inputs);
  sys.InputUnitValue = keepElements(sys.InputUnitValue, inputs);
  sys.InputDelayValue = keepElements(sys.InputDelayValue, inputs);
  sys.InputGroupValue = keepGroups(sys.InputGroupValue, inputs);
  sys.OutputNameValue = keepElements(sys.OutputNameValue, outputs);
  sys.OutputUnitValue = keepElements(sys.OutputUnitValue, outputs);
  sys.OutputDelayValue = keepElements(sys.OutputDelayValue, outputs);
  sys.OutputGroupValue = keepGroups(sys.OutputGroupValue, outputs);
  if ~isa(sys, 'ss') && ~isscalar(sys.IODelayValue)
    ioDelay = sys.IODelayValue;
    sys.IODelayValue = ioDelay(outputs, inputs);
  end
end
%=============================================================================
function value = keepElements(value, kept)
  if ~isempty(value) && (iscell(value) || ~isscalar(value))
    value = reshape(value(kept), [], 1);
  end
end
%=============================================================================
function groups = keepGroups(groups, kept)
  if isempty(groups)
    return
  end
  if iscell(groups)
    isUsed = false(size(groups, 1), 1);
    for k = 1:size(groups, 1)
      [isKept, position] = ismember(groups{k, 1}, kept);
      isUsed(k) = any(isKept);
      groups{k, 1} = position(isKept);
    end
    groups = groups(isUsed, :);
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
