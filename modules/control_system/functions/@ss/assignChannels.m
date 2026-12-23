%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignChannels(sys, outputs, inputs, value)
  [outputCount, inputCount] = size(sys);
  allInputs = isequal(sort(inputs), 1:inputCount);
  % the assigned outputs get their own states, driven by the other inputs only
  kept = withoutChannels(value);
  others = setdiff(1:outputCount, outputs);
  if ~allInputs
    otherInputs = setdiff(1:inputCount, inputs);
    [rest, kept] = ignoreUnusedDelays(part(sys, outputs, otherInputs), kept, 'horizontal');
    kept = lti.joinModels(rest, kept, 'horizontal');
    [~, order] = sort([otherInputs, inputs]);
  else
    [~, order] = sort(inputs);
  end
  kept = lti.keepChannelMetadata(selectChannels(kept, 1:numel(outputs), order), 1:numel(outputs), order);
  if ~isempty(others)
    [rest, kept] = ignoreUnusedDelays(part(sys, others, 1:inputCount), kept, 'vertical');
    kept = lti.joinModels(rest, kept, 'vertical');
  end
  [~, order] = sort([others, outputs]);
  kept = lti.keepChannelMetadata(selectChannels(kept, order, 1:inputCount), order, 1:inputCount);
  for name = {'A', 'B', 'C', 'D', 'E', 'StateNameValue', 'StatePathValue', 'StateUnitValue', 'TsValue', ...
      'InternalDelayValue', 'DelayForm', 'InputDelayValue', 'OutputDelayValue'}
    sys.(name{1}) = kept.(name{1});
  end
end
%=============================================================================
function res = part(sys, outputs, inputs)
  res = removeIsolatedStates(selectChannels(sys, outputs, inputs));
  res = withoutChannels(lti.keepChannelMetadata(res, outputs, inputs));
end
%=============================================================================
function [left, right] = ignoreUnusedDelays(left, right, operation)
  % the delay of an input or output without effect follows the one of the other model
  if strcmp(operation, 'vertical')
    name = 'InputDelayValue';
    leftDelay = left.InputDelay;
    rightDelay = right.InputDelay;
    dimension = 1;
  else
    name = 'OutputDelayValue';
    leftDelay = left.OutputDelay;
    rightDelay = right.OutputDelay;
    dimension = 2;
  end
  if isequal(leftDelay, rightDelay)
    return
  end
  isUnused = reshape(all(isUnusedChannel(left), dimension), [], 1);
  leftDelay(isUnused) = rightDelay(isUnused);
  isUnused = reshape(all(isUnusedChannel(right), dimension), [], 1);
  rightDelay(isUnused) = leftDelay(isUnused);
  left.(name) = leftDelay;
  right.(name) = rightDelay;
end
%=============================================================================
function res = isUnusedChannel(sys)
  [ny, nu] = size(sys);
  res = false(ny, nu);
  for i = 1:ny
    for j = 1:nu
      channel = removeIsolatedStates(selectChannels(sys, i, j));
      res(i, j) = isstatic(channel) && channel.D == 0;
    end
  end
end
%=============================================================================
function sys = withoutChannels(sys)
  for name = {'InputNameValue', 'InputUnitValue', 'OutputNameValue', 'OutputUnitValue'}
    sys.(name{1}) = {};
  end
  sys.InputGroupValue = [];
  sys.OutputGroupValue = [];
end
%=============================================================================
