%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function names = linkPropNames(targets, names)
  % the names a link keeps, as each target spells them: a name no target has
  % is left out with a warning
  names = nameList(names);
  if isempty(targets)
    return
  end
  known = fieldnames(get(targets(1)));
  kept = false(size(names));
  for k = 1:numel(names)
    [names{k}, kept(k)] = knownName(known, names{k});
  end
  names = names(kept);
  [~, first] = unique(names, 'stable');
  names = reshape(names(sort(first)), 1, []);
end
%=============================================================================
function names = nameList(names)
  if (ischar(names) && isrow(names)) || isStringScalar(names)
    names = {char(names)};
  elseif isstring(names)
    names = cellstr(names);
  end
  if ~iscellstr(names)
    error('Nelson:linkprop:invalidNames', ...
      'Property names must be a character vector, a string array or a cell array of character vectors.');
  end
  names = reshape(names, 1, []);
end
%=============================================================================
function [name, found] = knownName(known, name)
  match = known(strcmpi(known, name));
  found = ~isempty(match);
  if found
    name = match{1};
  else
    warning('Nelson:linkprop:unknownProperty', '''%s'' is not a property of the targets.', name);
  end
end
%=============================================================================
