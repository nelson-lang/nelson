%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function units = ssp_parse_units(owner)
  % Units declared under an ssc:Units child of owner.
  %   units(k).name, .description and .baseUnit (struct with the SI exponents
  %   kg, m, s, A, K, mol, cd, rad and the factor and offset), .node
  units = struct('name', {}, 'description', {}, 'baseUnit', {}, 'node', {});
  unitsNode = ssp_kid(owner, 'Units');
  if isempty(unitsNode)
    return
  end
  list = ssp_kids(unitsNode, 'Unit', 'ssc');
  for k = 1:numel(list)
    u = list{k};
    b = ssp_kid(u, 'BaseUnit', 'ssc');
    base = struct('kg', 0, 'm', 0, 's', 0, 'A', 0, 'K', 0, 'mol', 0, 'cd', 0, 'rad', 0, ...
      'factor', 1, 'offset', 0);
    f = fieldnames(base);
    for i = 1:numel(f)
      txt = ssp_attr(b, f{i}, '');
      if ~isempty(txt)
        base.(f{i}) = str2double(txt);
      end
    end
    units(end + 1) = struct('name', ssp_attr(u, 'name'), 'description', ssp_attr(u, 'description'), ...
      'baseUnit', base, 'node', u); %#ok<AGROW>
  end
end
%=============================================================================
