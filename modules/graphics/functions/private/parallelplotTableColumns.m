%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [data, labels, categoryNames, taken] = parallelplotTableColumns(tbl, variables)
  % The coordinates of a parallel plot read from a table. A numeric variable gives
  % its values. A categorical, string, cell array of text or logical variable gives
  % the codes 1..m of the categories present, in the order of its categories
  % (text sorted, false before true), NaN where a value is missing; categoryNames{k}
  % names them, {} for a numeric coordinate. Without variables, every variable of
  % one of these kinds is taken; taken names the variables read.
  explicitVariables = ~isempty(variables);
  if isempty(variables)
    variables = tbl.Properties.VariableNames;
  elseif isnumeric(variables) || islogical(variables)
    % variables given by their indices or by a mask
    names = tbl.Properties.VariableNames;
    try
      variables = names(variables(:)');
    catch
      error('Nelson:graphics:unrecognizedTableVariable', 'Unrecognized table variable.');
    end
  end
  labels = {};
  data = [];
  categoryNames = {};
  taken = {};
  rows = height(tbl);
  for k = 1:numel(variables)
    name = variables{k};
    if ~any(strcmp(name, tbl.Properties.VariableNames))
      error('Nelson:graphics:unrecognizedTableVariable', 'Unrecognized table variable.');
    end
    value = tbl.(name);
    if isnumeric(value)
      [data, labels, categoryNames] = appendColumns(data, labels, categoryNames, name, ...
        double(value), {}, rows);
      taken{end + 1} = name;
    elseif iscategorical(value) || isstring(value) || iscellstr(value) || islogical(value)
      [codes, names] = categoryCodes(value);
      [data, labels, categoryNames] = appendColumns(data, labels, categoryNames, name, ...
        codes, names, rows);
      taken{end + 1} = name;
    elseif explicitVariables
      error('Nelson:graphics:numericTableVariableExpected', 'Numeric table variable expected.');
    end
  end
  if isempty(data)
    error('Nelson:parallelplot:invalidTable', 'Table must contain numeric variables.');
  end
end
%=============================================================================
function [codes, names] = categoryCodes(value)
  % codes of the categories present, renumbered from 1 in category order
  if islogical(value)
    value = categorical(double(value(:)), [0 1], {'false', 'true'});
  elseif ~iscategorical(value)
    value = categorical(value(:));
  end
  value = value(:);
  codes = double(value);
  names = categories(value);
  defined = ~isnan(codes);
  present = false(numel(names), 1);
  present(codes(defined)) = true;
  renumbered = cumsum(present);
  codes(defined) = renumbered(codes(defined));
  names = reshape(names(present), 1, []);
end
%=============================================================================
function [data, labels, categoryNames] = appendColumns(data, labels, categoryNames, name, ...
    value, names, expectedRows)
  if isvector(value)
    value = value(:);
  end
  if size(value, 1) ~= expectedRows
    error('Nelson:graphics:invalidTableVariables', 'Table variables must have compatible row counts.');
  end
  data = [data, value];
  if size(value, 2) == 1
    labels{end + 1} = name;
    categoryNames{end + 1} = names;
  else
    for k = 1:size(value, 2)
      labels{end + 1} = [name, '_', num2str(k)];
      categoryNames{end + 1} = {};
    end
  end
end
%=============================================================================
