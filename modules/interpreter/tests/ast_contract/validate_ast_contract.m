%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
function validate_ast_contract(update)
  if nargin == 0
    update = false;
  end
  folder = fileparts(mfilename('fullpath'));
  etc = fullfile(fileparts(fileparts(folder)), 'etc');
  schema = jsondecode(fileread(fullfile(etc, 'ast.schema.json')));
  lf = char(10);
  sources = {
    'expression', ['y = k * x;' lf 'z = {0x2A, ''it''''s''};'];
    'control', ['if x' lf '  for k = 1:3' lf '    y = a{k};' lf '  end' lf 'else' lf '  y = 0;' lf 'end'];
    'access', ['global x y' lf 'persistent z' lf 'import pkg.*' lf 'v = a{1}.field(end, :);' lf 'e = []; c = {};'];
    'group', 'v = (a + b) * (c - d); w = A(1, end - 1);';
    'function', ['function y = example(x)' lf 'arguments' lf ' x (1,1) double = 2' lf 'end' lf 'y = x + 1;' lf 'end'];
    'function_continuation', ['function y = example(x)' lf 'arguments' lf '  x (1, ...' lf '     2) double = [1 2]' lf 'end' lf 'y = x;' lf 'end'];
    'recovery', 'function y = broken(';
    'class', ['classdef Example' lf 'end'];
    'class_members', ['classdef (Sealed) Example < Base' lf 'properties (SetAccess = private)' lf ' Value (1,1) double = 4' lf 'end' lf 'methods' lf 'function y = read(obj, x)' lf ' y = x + 1;' lf 'end' lf 'end' lf 'events' lf ' Changed' lf 'end' lf 'end'];
    'enumeration', ['classdef Color' lf 'enumeration' lf ' Red(1)' lf ' Blue(2)' lf 'end' lf 'end'];
    'prototype', ['classdef (Abstract) Shape' lf 'methods (Abstract)' lf ' y = area(obj)' lf 'end' lf 'end'];
    'class_local', ['classdef Example' lf 'methods (Static)' lf 'function y = value(x)' lf ' y = helper(x);' lf 'end' lf 'end' lf 'end' lf 'function y = helper(x)' lf ' y = x + 1;' lf 'end'];
    'class_signatures', ['classdef Example' lf 'methods (Static)' lf 'function y = value(x)' lf 'arguments' lf ' x double' lf 'end' lf ' y = x;' lf 'end' lf 'end' lf 'end' lf 'function y = helper(x)' lf 'arguments' lf ' x double' lf 'end' lf ' y = x;' lf 'end']
  };
  for k = 1:size(sources, 1)
    name = sources{k, 1};
    source = sources{k, 2};
    path = fullfile(folder, [name '.json']);
    actualText = nelson.introspection.astparse(source, 'Source', 'text', 'Format', 'json');
    actual = jsondecode(actualText);
    if update
      filewrite(path, [jsonprettyprint(actualText) lf]);
    end
    document = jsondecode(fileread(path));
    assert(ast_contract_schema_valid(document, schema), ['Invalid AST fixture: ' name]);
    ast_contract_check_tree(document);
    declarations = ast_contract_check_declarations(document, source);
    if any(strcmp(name, {'function', 'function_continuation', 'class_signatures'}))
      assert(declarations > 0, ['Missing declarations in ' name]);
    end
    assert(isequaln(actual, document), ['AST export differs from fixture: ' name]);
    invalid = document;
    invalid.schemaVersion = '1.1.0';
    assert(~ast_contract_schema_valid(invalid, schema));
    invalid.schemaVersion = '999.0.0';
    assert(~ast_contract_schema_valid(invalid, schema));
    invalid = document;
    invalid.requiredFeatures{end + 1} = 'future-feature';
    assert(~ast_contract_schema_valid(invalid, schema));
    invalid = document;
    invalid.root.id = 0;
    assert(~ast_contract_schema_valid(invalid, schema));
  end
  invalid = jsondecode(fileread(fullfile(folder, 'expression.json')));
  invalid.root.children(1).id = invalid.root.id;
  assert_tree_rejected(invalid);
  invalid = jsondecode(fileread(fullfile(folder, 'expression.json')));
  invalid.root.children(1).span.endByte = invalid.root.span.endByte + 1;
  assert_tree_rejected(invalid);
  contracts = {'signature', 'signature_native'; 'resolution', 'resolution_native'; ...
    'dependencies', 'dependencies_empty'; 'dependencies', 'dependencies_reference'};
  for k = 1:size(contracts, 1)
    contract = jsondecode(fileread(fullfile(etc, [contracts{k, 1} '.schema.json'])));
    sample = jsondecode(fileread(fullfile(folder, [contracts{k, 2} '.json'])));
    assert(ast_contract_schema_valid(sample, contract));
    if strcmp(contracts{k, 1}, 'signature')
      invalid = sample;
      invalid.Coverage = 'invented';
    elseif strcmp(contracts{k, 1}, 'resolution')
      invalid = sample;
      invalid.Status = 'invented';
    else
      invalid = struct('Name', 'missing fields');
    end
    assert(~ast_contract_schema_valid(invalid, contract));
  end
  disp('PASS AST contract fixtures and schemas');
end

function assert_tree_rejected(document)
  rejected = false;
  try
    ast_contract_check_tree(document);
  catch
    rejected = true;
  end
  assert(rejected, 'Invalid AST tree was accepted.');
end
