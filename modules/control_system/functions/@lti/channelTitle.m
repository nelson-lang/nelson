%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function txt = channelTitle(sys, index)
  % title of the channels of an input, empty when no title is needed
  [outputCount, inputCount] = size(sys);
  inputName = nameAt(sys.InputNameValue, index);
  outputName = '';
  if outputCount == 1
    outputName = nameAt(sys.OutputNameValue, 1);
  end
  txt = '';
  if inputCount == 1 && outputCount == 1 && isempty(inputName) && isempty(outputName)
    return
  end
  if isempty(inputName) && inputCount > 1
    inputName = int2str(index);
  end
  if ~isempty(inputName)
    if outputCount > 1
      txt = sprintf(_('From input %s to output...'), inputName);
    elseif isempty(outputName)
      txt = sprintf(_('From input %s to output:'), inputName);
    else
      txt = sprintf(_('From input %s to output %s:'), inputName, outputName);
    end
  elseif outputCount > 1
    txt = _('From input to output...');
  else
    txt = sprintf(_('From input to output %s:'), outputName);
  end
end
%=============================================================================
function name = nameAt(names, index)
  name = '';
  if index <= numel(names) && ~isempty(names{index})
    name = ['"', names{index}, '"'];
  end
end
%=============================================================================
