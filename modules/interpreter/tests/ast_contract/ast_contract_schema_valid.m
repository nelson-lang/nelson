%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
function valid = ast_contract_schema_valid(value, schema, root)
  if nargin < 3
    root = schema;
  end
  valid = true;
  if isfield(schema, 'x_ref')
    reference = schema.x_ref;
    if ~startsWith(reference, '#/$defs/')
      valid = false;
      return;
    end
    valid = ast_contract_schema_valid(value, root.x_defs.(reference(9:end)), root);
    return;
  end
  if isfield(schema, 'type')
    switch schema.type
      case 'object'
        valid = isstruct(value) && isscalar(value);
      case 'array'
        valid = iscell(value) || isstruct(value) || ...
          (isnumeric(value) && (isvector(value) || isempty(value))) || islogical(value);
      case 'string'
        valid = ischar(value) || (isstring(value) && isscalar(value));
      case 'integer'
        valid = isnumeric(value) && isscalar(value) && isreal(value) && isfinite(value) && value == fix(value);
      case 'number'
        valid = isnumeric(value) && isscalar(value) && isreal(value) && isfinite(value);
      case 'boolean'
        valid = islogical(value) && isscalar(value);
      otherwise
        valid = false;
    end
    if ~valid
      return;
    end
  end
  if isfield(schema, 'const') && ~isequaln(value, schema.const)
    valid = false;
    return;
  end
  if isfield(schema, 'enum')
    valid = false;
    for k = 1:numel(schema.enum)
      if isequaln(value, schema.enum{k})
        valid = true;
        break;
      end
    end
    if ~valid
      return;
    end
  end
  if isfield(schema, 'minimum') && value < schema.minimum
    valid = false;
    return;
  end
  if isfield(schema, 'pattern') && isempty(regexp(value, schema.pattern, 'once'))
    valid = false;
    return;
  end
  if isfield(schema, 'required')
    if ~isstruct(value)
      valid = false;
      return;
    end
    for k = 1:numel(schema.required)
      if ~isfield(value, schema.required{k})
        valid = false;
        return;
      end
    end
  end
  if isfield(schema, 'properties') && isstruct(value)
    names = fieldnames(value);
    allowed = fieldnames(schema.properties);
    for k = 1:numel(names)
      name = names{k};
      if isfield(schema.properties, name)
        if ~ast_contract_schema_valid(value.(name), schema.properties.(name), root)
          valid = false;
          return;
        end
      elseif isfield(schema, 'additionalProperties') && ~schema.additionalProperties
        valid = false;
        return;
      end
    end
  end
  if isfield(schema, 'items')
    for k = 1:numel(value)
      if iscell(value)
        item = value{k};
      else
        item = value(k);
      end
      if ~ast_contract_schema_valid(item, schema.items, root)
        valid = false;
        return;
      end
    end
  end
  if isfield(schema, 'uniqueItems') && schema.uniqueItems
    for k = 1:numel(value)
      for j = k + 1:numel(value)
        if iscell(value)
          equal = isequaln(value{k}, value{j});
        else
          equal = isequaln(value(k), value(j));
        end
        if equal
          valid = false;
          return;
        end
      end
    end
  end
  for keyword = {'allOf', 'anyOf', 'oneOf'}
    name = keyword{1};
    if isfield(schema, name)
      count = 0;
      choices = schema.(name);
      for k = 1:numel(choices)
        if iscell(choices)
          choice = choices{k};
        else
          choice = choices(k);
        end
        count = count + ast_contract_schema_valid(value, choice, root);
      end
      if (strcmp(name, 'allOf') && count ~= numel(choices)) || ...
          (strcmp(name, 'anyOf') && count == 0) || ...
          (strcmp(name, 'oneOf') && count ~= 1)
        valid = false;
        return;
      end
    end
  end
  if isfield(schema, 'if') && ast_contract_schema_valid(value, schema.if, root) && ...
      isfield(schema, 'then')
    valid = ast_contract_schema_valid(value, schema.then, root);
  end
end
