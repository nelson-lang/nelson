%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [outputs, inputs] = channelIndices(sys, subs)
  % outputs and inputs selected by sys(subs)
  [outputCount, inputCount] = size(sys);
  if numel(subs) == 1
    if outputCount == 1
      subs = {1, subs{1}};
    elseif inputCount == 1
      subs = {subs{1}, 1};
    end
    if numel(subs) == 1 || (ischar(subs{1}) && strcmp(subs{1}, ':')) || (ischar(subs{2}) && strcmp(subs{2}, ':'))
      error('Nelson:control_system:mimoSubscripts', ...
        'Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.');
    end
  end
  if any(cellfun(@(x) ~isequal(x, 1) && ~isequal(x, ':'), subs(3:end)))
    error('Nelson:control_system:indexOutOfRange', 'some index in %s is out of range.', 'sys');
  end
  outputs = indicesOf(subs{1}, outputCount, sys, 'Output');
  inputs = indicesOf(subs{2}, inputCount, sys, 'Input');
end
%=============================================================================
function index = indicesOf(index, count, sys, side)
  if ischar(index) && strcmp(index, ':')
    index = 1:count;
  elseif ischar(index) || isstring(index) || iscellstr(index)
    index = lti.channelsFromNames(cellstr(index), sys.([side, 'Name']), sys.([side, 'Group']));
  elseif islogical(index)
    index = find(index);
  end
  index = reshape(index, 1, []);
  if ~isnumeric(index) || any(index < 1) || any(index > count) || any(index ~= fix(index))
    error('Nelson:control_system:indexOutOfRange', 'some index in %s is out of range.', 'sys');
  end
end
%=============================================================================
