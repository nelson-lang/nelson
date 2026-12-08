%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function interactionOptionsDisplay(obj, name)
  % header, then one aligned line per property; switch states read on/off
  if nargin > 1 && ~isempty(name)
    fprintf('%s =\n\n', name);
  end
  fprintf('  %s with properties:\n\n', class(obj));
  names = properties(obj);
  width = max(cellfun(@numel, names));
  for k = 1:numel(names)
    fprintf('%s%s: %s\n', blanks(width + 4 - numel(names{k})), names{k}, ...
      valueText(obj.(names{k})));
  end
  fprintf('\n');
end
%=============================================================================
function str = valueText(value)
  if isa(value, 'nelson.lang.OnOffSwitchState')
    str = char(value);
  elseif isstring(value)
    str = ['"', char(value), '"'];
  else
    str = ['[', strtrim(num2str(value)), ']'];
    str = regexprep(str, '\s+', ' ');
  end
end
%=============================================================================
