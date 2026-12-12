%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function text = videoDisplayValue(value)
  % a property value as the display of VideoWriter and VideoReader shows it
  if ischar(value)
    text = ['''', value, ''''];
  elseif isempty(value)
    text = '[]';
  elseif isscalar(value) && (isnumeric(value) || islogical(value))
    text = sprintf('%.5g', double(value));
  else
    text = sprintf('[%dx%d %s]', size(value, 1), size(value, 2), class(value));
  end
end
%=============================================================================
