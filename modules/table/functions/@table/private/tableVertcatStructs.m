%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [st, nRows] = tableVertcatStructs(st, nRows, structB, nB)
  % [A; B] on the structures of two tables of heights nRows and nB. Both
  % tables have the same variables, matched by name and kept in the order
  % of A, unless one of them has neither variables nor rows. A keeps its
  % properties; the ones it leaves unset are taken from B.
  % a table built in C++ has only VariableNames, VariableTypes and RowNames
  props = st.Properties;
  if ~isfield(props, 'CustomProperties')
    st.Properties = withDefaultProperties(props);
  end
  stB = structB;
  props = structB.Properties;
  if ~isfield(props, 'CustomProperties')
    stB.Properties = withDefaultProperties(props);
  end
  namesA = st.Properties.VariableNames;
  namesB = stB.Properties.VariableNames;
  isEmptyA = nRows == 0 && isempty(namesA);
  isEmptyB = nB == 0 && isempty(namesB);
  % the row names of a table without variables nor rows do not count
  if isEmptyB
    rowNames = st.Properties.RowNames;
  elseif isEmptyA
    rowNames = tableVertcatRowNames({}, 0, stB.Properties.RowNames, nB);
  else
    rowNames = tableVertcatRowNames(st.Properties.RowNames, nRows, stB.Properties.RowNames, nB);
  end
  order = []; % variables of B in the order of A
  if isEmptyA && ~isEmptyB
    % the variables are the ones of B, and so is their metadata
    order = 1:length(namesB);
    st.data = stB.data;
    perVariable = {'VariableNames', 'VariableTypes', 'VariableDescriptions', 'VariableUnits', 'VariableContinuity'};
    for k = 1:length(perVariable)
      st.Properties.(perVariable{k}) = stB.Properties.(perVariable{k});
    end
  elseif ~isEmptyB
    if isequal(namesA, namesB)
      order = 1:length(namesA);
    else
      [isFound, order] = ismember(namesA, namesB);
      if length(namesA) ~= length(namesB) || ~all(isFound)
        error('Nelson:table:vertcatVariableNamesMismatch', ...
          'All tables to be vertically concatenated must have identical variable names.');
      end
      order = reshape(order, 1, []);
    end
    if nRows == 0
      % A adds no rows: the variables of B, with their types
      for v = 1:length(namesA)
        st.data.(namesA{v}) = stB.data.(namesA{v});
      end
      st.Properties.VariableTypes = reorderedMetadata(stB.Properties.VariableTypes, order);
    elseif isempty(namesA)
      st.data = repmat(struct(), nRows + nB, 0);
    elseif nB > 0
      for v = 1:length(namesA)
        st.data.(namesA{v}) = [st.data.(namesA{v}); stB.data.(namesA{v})];
      end
    end
    perVariable = {'VariableDescriptions', 'VariableUnits', 'VariableContinuity'};
    for k = 1:length(perVariable)
      % a 0-by-0 value is unset
      field = perVariable{k};
      valueB = stB.Properties.(field);
      if size(valueB, 1) ~= 0 || size(valueB, 2) ~= 0
        valueA = st.Properties.(field);
        if size(valueA, 1) == 0 && size(valueA, 2) == 0
          st.Properties.(field) = reorderedMetadata(valueB, order);
        end
      end
    end
  end
  [props, isChanged] = tableVertcatTableProperties(st.Properties, stB.Properties);
  if isChanged
    st.Properties = props;
  end
  customB = stB.Properties.CustomProperties;
  if isstruct(customB) && numel(fieldnames(customB)) > 0
    % a table without variables nor rows has no per-variable values to give
    hasVariablesFromB = ~isEmptyB || isempty(st.Properties.VariableNames);
    st = vertcatCustomProperties(st, stB, customB, order, hasVariablesFromB);
  end
  st.Properties.RowNames = rowNames;
  nRows = nRows + nB;
end
%=============================================================================
function props = withDefaultProperties(props)
  % Properties of a table not refreshed yet may lack fields: the default
  % ones are added, the stored ones are kept as they are.
  names = {'DimensionNames', 'Description', 'UserData', 'VariableNames', 'VariableTypes', ...
    'VariableDescriptions', 'VariableUnits', 'VariableContinuity', 'RowNames', 'CustomProperties'};
  isMissing = ~isfield(props, names);
  defaults = {{'Row', 'Variables'}, '', [], cell(1, 0), strings(1, 0), {}, {}, [], {}, struct()};
  for k = find(isMissing)
    props.(names{k}) = defaults{k};
  end
end
%=============================================================================
function value = reorderedMetadata(value, order)
  % per-variable metadata of B for the variables of A
  if numel(value) == numel(order)
    value = reshape(value(order), 1, []);
  end
end
%=============================================================================
function st = vertcatCustomProperties(st, stB, customB, order, hasVariablesFromB)
  % Custom properties of [A; B]: the ones of A, those it does not have or
  % leaves empty being taken from B (customB, not empty), per-variable ones
  % for the variables of A (order) when hasVariablesFromB.
  namesB = fieldnames(customB);
  custom = st.Properties.CustomProperties;
  if ~isstruct(custom)
    custom = struct();
  end
  perVariableA = {};
  if isfield(st, 'VariableCustomProperties')
    perVariableA = st.VariableCustomProperties;
  end
  perVariableB = {};
  if isfield(stB, 'VariableCustomProperties')
    perVariableB = stB.VariableCustomProperties;
  end
  isPerVariable = ismember(namesB, perVariableB);
  isTaken = false(size(namesB));
  for k = 1:length(namesB)
    name = namesB{k};
    if (isfield(custom, name) && ~isempty(custom.(name))) || (isPerVariable(k) && ~hasVariablesFromB)
      continue
    end
    value = customB.(name);
    if isPerVariable(k)
      value = reorderedMetadata(value, order);
    end
    custom.(name) = value;
    isTaken(k) = true;
  end
  added = setdiff(namesB(isTaken & isPerVariable), perVariableA, 'stable');
  st.Properties.CustomProperties = custom;
  st.VariableCustomProperties = [reshape(perVariableA, 1, []), reshape(added, 1, [])];
end
%=============================================================================
