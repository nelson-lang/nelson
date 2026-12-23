%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = subsasgn(sys, s, value)
  switch s(1).type
    case '()'
      if numel(s) > 1
        value = subsasgn(subsref(sys, s(1)), s(2:end), value);
      end
      if lti.isModelArray(sys, value) || numel(s(1).subs) > 2
        subs = s(1).subs;
        if isscalar(subs)
          [outputs, inputs] = lti.channelIndices(sys, subs);
          subs = {outputs, inputs};
          if ~lti.isDeletionValue(value)
            % a single index only addresses the first model
            subs{3} = 1;
          end
        end
        if ~lti.isDeletionValue(value) && isnumeric(value) && isempty(value)
          error('Nelson:control_system:dimagree:matrixDimensionsAgree', 'Matrix dimensions must agree.');
        end
        if isnumeric(value) && isempty(value)
          value = [];
        end
        sys = lti.assignModels(sys, subs, value);
      elseif numel(s) == 1 && lti.isDeletionValue(value)
        [outputs, inputs] = lti.remainingChannels(sys, s(1).subs);
        sys = lti.keepChannelMetadata(selectChannels(sys, outputs, inputs), outputs, inputs);
      else
        sys = assignSubsystem(sys, s(1).subs, value);
      end
    case '.'
      name = dotName(sys, s(1).subs);
      if numel(s) > 1
        value = subsasgn(get(sys, name), s(2:end), value);
      end
      if lti.isModelArray(sys)
        sys = lti.setArrayProperty(sys, name, value);
      else
        sys = assignProperty(sys, name, value);
      end
    otherwise
      error('Nelson:control_system:invalidSubscript:illegalIndexingStructureArgumentTypeValue', ...
        'Illegal indexing structure argument: type %s expected.', "'.' or '()'");
  end
  varargout{1} = sys;
end
%=============================================================================
function sys = assignSubsystem(sys, subs, value)
  if isnumeric(value) && isempty(value)
    error('Nelson:control_system:dimagree:matrixDimensionsAgree', 'Matrix dimensions must agree.');
  end
  if isa(sys, 'frd')
    value = withSamePoints(sys, value);
  else
    value = feval(class(sys), value);
  end
  lti.checkSampleTimeCompatibility(sys, value);
  [outputCount, inputCount] = size(sys);
  if numel(subs) == 1 && (outputCount ~= 1 || inputCount ~= 1)
    error('Nelson:control_system:mimoSubscripts', ...
      'Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.');
  end
  if numel(subs) == 1
    subs{2} = 1;
  end
  outputs = assignedChannels(subs{1}, outputCount, sys.OutputName, sys.OutputGroup);
  inputs = assignedChannels(subs{2}, inputCount, sys.InputName, sys.InputGroup);
  if isequal(size(value), [1, 1])
    value = selectChannels(value, ones(1, numel(outputs)), ones(1, numel(inputs)));
    value = lti.keepChannelMetadata(value, ones(1, numel(outputs)), ones(1, numel(inputs)));
  end
  if ~isequal(size(value), [numel(outputs), numel(inputs)])
    error('Nelson:control_system:dimagree:matrixDimensionsAgree', 'Matrix dimensions must agree.');
  end
  addedOutputs = max([outputs, outputCount]) - outputCount;
  addedInputs = max([inputs, inputCount]) - inputCount;
  if addedOutputs > 0 || addedInputs > 0
    [~, added] = lti.toCommonModel(sys, zeros(addedOutputs, addedInputs));
    sys = lti.clearDescription(append(sys, added));
    sys = nameAddedChannels(sys, value, outputs, outputCount, inputs, inputCount);
  end
  sys = assignChannels(sys, outputs, inputs, value);
end
%=============================================================================
function index = assignedChannels(index, count, names, groups)
  if ischar(index) && strcmp(index, ':')
    index = 1:count;
  elseif ischar(index) || isstring(index) || iscellstr(index)
    index = lti.channelsFromNames(cellstr(index), names, groups);
  elseif islogical(index)
    index = find(index);
  end
  index = reshape(index, 1, []);
  if ~isnumeric(index) || ~isreal(index) || any(index < 1) || any(index ~= fix(index))
    error('Nelson:control_system:invalidIndex', 'Index out of bounds or not a scalar.');
  end
end
%=============================================================================
function sys = nameAddedChannels(sys, value, outputs, outputCount, inputs, inputCount)
  for field = {'Name', 'Unit'}
    names = sys.(['Output', field{1}]);
    added = value.(['Output', field{1}]);
    names(outputs(outputs > outputCount)) = added(outputs > outputCount);
    sys.(['Output', field{1}]) = names;
    names = sys.(['Input', field{1}]);
    added = value.(['Input', field{1}]);
    names(inputs(inputs > inputCount)) = added(inputs > inputCount);
    sys.(['Input', field{1}]) = names;
  end
end
%=============================================================================
