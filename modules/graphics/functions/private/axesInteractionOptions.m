%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [names, values] = axesInteractionOptions(kind, arguments)
  % The name-value options of an interaction of that kind, the names completed
  % (case and abbreviation ignored).
  known = [repmat({'Dimensions'}, 1, axesInteractionHasDimensions(kind)), ...
    repmat({'SnapToDataVertex'}, 1, strcmp(kind, 'datatip'))];
  names = arguments(1:2:end);
  values = arguments(2:2:end);
  isName = @(n) (ischar(n) && isrow(n)) || (isstring(n) && isscalar(n));
  if mod(numel(arguments), 2) ~= 0 || ~all(cellfun(isName, names))
    error('Nelson:graphics:interaction:missingValue', 'Each option needs a value.');
  end
  for k = 1:numel(names)
    name = char(names{k});
    match = known(strncmpi(name, known, max(numel(name), 1)));
    if isempty(match)
      error('Nelson:graphics:interaction:unknownOption', ...
        '''%s'' is not an option of this interaction.', name);
    end
    names{k} = match{1};
  end
end
%=============================================================================
