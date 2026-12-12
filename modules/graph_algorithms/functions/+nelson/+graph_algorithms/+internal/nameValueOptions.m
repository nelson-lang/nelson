%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function opts = nameValueOptions(args, defaults)
  % Internal: parse Name, Value pairs (names are case-insensitive) into the
  % fields of the defaults structure.
  opts = defaults;
  names = fieldnames(defaults);
  if mod(numel(args), 2) ~= 0
    error('Nelson:graph_algorithms:invalidNameValue', _('Name-value arguments must come in pairs.'));
  end
  for k = 1:2:numel(args)
    name = args{k};
    if isstring(name) && isscalar(name)
      name = char(name);
    end
    if ~ischar(name)
      error('Nelson:graph_algorithms:invalidNameValue', _('Name-value arguments must come in pairs.'));
    end
    match = find(strcmpi(names, name));
    if isempty(match)
      error('Nelson:graph_algorithms:unknownOption', _('Unknown option: %s.'), name);
    end
    opts.(names{match}) = args{k + 1};
  end
end
%=============================================================================
