%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function values = arraySize(sys, outputCount, position)
  % size of an array of models: outputs, inputs, then the dimensions of the array
  values = {};
  models = sys.ModelsValue;
  sz = [size(models{1}), size(models)];
  if nargin > 2
    if position < 1
      error('Nelson:validators:mustBePositiveInteger', '%s must be a positive integer.', 'Second argument');
    end
    values{1} = 1;
    if position <= numel(sz)
      values{1} = sz(position);
    end
    return
  end
  if outputCount == 0
    displaySize(sys, sz);
  elseif outputCount == 1
    values{1} = sz;
  else
    sz(end + 1:outputCount) = 1;
    values = num2cell(sz(1:outputCount));
  end
end
%=============================================================================
function displaySize(sys, sz)
  dimensions = strjoin(arrayfun(@int2str, sz(3:end), 'UniformOutput', false), 'x');
  switch class(sys)
    case 'ss'
      disp(sprintf(_('%s array of state-space models.'), dimensions));
      counts = cellfun(@(x) size(x.A, 1), sys.ModelsValue);
      low = min(counts(:));
      high = max(counts(:));
      if low == high
        disp(sprintf(_('Each model has %d outputs, %d inputs, and %d states.'), sz(1), sz(2), low));
      else
        disp(sprintf(_('Each model has %d outputs, %d inputs, and between %d and %d states.'), sz(1), sz(2), low, high));
      end
      return
    case 'zpk'
      disp(sprintf(_('%s array of zero-pole-gain models.'), dimensions));
    case 'frd'
      disp(sprintf(_('%s array of frequency responses.'), dimensions));
    otherwise
      disp(sprintf(_('%s array of transfer functions.'), dimensions));
  end
  disp(sprintf(_('Each model has %d outputs and %d inputs.'), sz(1), sz(2)));
end
%=============================================================================
