%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function expandedText = propertiesText(sys)
  % one line per property
  props = lti.propertyNames(class(sys));
  expandedText = '';
  width = 0;
  for k = 1:numel(props)
    width = max(width, length(props{k}));
  end
  for k = 1:numel(props)
    name = props{k};
    try
      value = get(sys, name);
      expandedText = [expandedText, '    ', repmat(' ', 1, width - length(name)), ...
        name, ': ', ltiCompactPropertyValue(value), char(10)];
    catch
    end
  end
end
%=============================================================================
function text = ltiCompactPropertyValue(value)
  if isempty(value)
    text = ltiEmptyValueText(value);
  elseif ischar(value)
    if size(value, 1) == 1
      text = ['''', value, ''''];
    else
      text = ltiSizedValueText(value);
    end
  elseif isstring(value)
    if isscalar(value)
      text = ['"', char(value), '"'];
    else
      text = ltiSizedValueText(value);
    end
  elseif isnumeric(value) || islogical(value)
    if isscalar(value) || numel(value) <= 10
      text = mat2str(value, 4);
    else
      text = ltiSizedValueText(value);
    end
  elseif iscell(value) && isscalar(value)
    text = ['{', ltiCompactPropertyValue(value{1}), '}'];
  else
    text = ltiSizedValueText(value);
  end
end
%=============================================================================
function text = ltiEmptyValueText(value)
  if iscell(value)
    text = '{}';
  elseif ischar(value)
    text = '''''';
  else
    text = '[]';
  end
end
%=============================================================================
function text = ltiSizedValueText(value)
  text = ['[', ltiSizeToString(size(value)), ' ', class(value), ']'];
end
%=============================================================================
function text = ltiSizeToString(sz)
  text = int2str(sz(1));
  for k = 2:length(sz)
    text = [text, 'x', int2str(sz(k))];
  end
end
%=============================================================================
