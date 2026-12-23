%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [outputs, inputs] = remainingChannels(sys, subs)
  % outputs and inputs kept by sys(subs) = []
  [outputCount, inputCount] = size(sys);
  if numel(subs) == 1
    if isColon(subs{1})
      error('Nelson:control_system:deleteAllSubscripts', ...
        'Use two or more subscripts to select or delete all elements, as in the "sys(:,:)" command.');
    end
    if outputCount == 1
      subs = {':', subs{1}};
    elseif inputCount == 1
      subs = {subs{1}, ':'};
    else
      error('Nelson:control_system:mimoSubscripts', ...
        'Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.');
    end
  end
  if numel(subs) ~= 2
    error('Nelson:control_system:invalidSubscript', '%s expected.', 'Two indices');
  end
  outputs = 1:outputCount;
  inputs = 1:inputCount;
  if isColon(subs{1}) && isColon(subs{2})
    outputs = zeros(1, 0);
  elseif isColon(subs{1})
    inputs = removeChannels(inputs, subs{2}, sys.InputName);
  elseif isColon(subs{2})
    outputs = removeChannels(outputs, subs{1}, sys.OutputName);
  else
    error('Nelson:types:invalidIndex:statementACanOnlyContainOne', ...
      'Statement A(...) = [] can only contain one non-colon index.');
  end
end
%=============================================================================
function tf = isColon(index)
  tf = ischar(index) && strcmp(index, ':');
end
%=============================================================================
function kept = removeChannels(kept, index, names)
  if ischar(index) || isstring(index) || iscellstr(index)
    index = channelsFromNames(cellstr(index), names);
  elseif islogical(index)
    index = find(index);
  elseif ~isnumeric(index) || ~isreal(index) || any(index(:) ~= fix(index(:)))
    error('Nelson:control_system:invalidDeletionIndex', ...
      'Array indices must be positive integers or logical values.');
  end
  if any(index(:) < 1) || any(index(:) > numel(kept))
    error('Nelson:control_system:deletionOutOfRange', 'Index is out of range for deletion.');
  end
  kept(index) = [];
end
%=============================================================================
function index = channelsFromNames(wanted, names)
  index = zeros(1, 0);
  for k = 1:numel(wanted)
    found = find(strcmp(names, wanted{k}));
    if isempty(found)
      error('Nelson:control_system:unknownChannel', 'The name "%s" does not match any channel.', wanted{k});
    end
    index = [index, reshape(found, 1, [])];
  end
end
%=============================================================================
