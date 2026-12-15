%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
function fuzz_ast_contract(seed, count)
  if nargin < 1
    seed = 20261215;
  end
  if nargin < 2
    count = 100;
  end
  previous = rng();
  cleanup = onCleanup(@() rng(previous));
  rng(seed);
  folder = fileparts(mfilename('fullpath'));
  schema = jsondecode(fileread(fullfile(fileparts(fileparts(folder)), 'etc', 'ast.schema.json')));
  cases = {};
  expected = [];
  for k = 1:count
    source = sprintf('%% café\r\nif x\r\n y = %s;\r\nend', expression(4));
    cases{end + 1} = source;
    expected(end + 1) = 1;
    cases{end + 1} = source(1:randi(length(source) - 1));
    expected(end + 1) = -1;
    if randi(4) == 1
      classSource = sprintf(['classdef Sample\r\nproperties\r\n Value = 1\r\nend\r\n' ...
        'methods\r\nfunction y = read(obj, x)\r\n y = %s;\r\nend\r\nend\r\nend'], expression(3));
      cases{end + 1} = classSource;
      expected(end + 1) = 1;
      cases{end + 1} = classSource(1:randi(length(classSource) - 1));
      expected(end + 1) = -1;
    end
  end
  invalid = {'function y = broken(', 'x = [1,', sprintf('if x\n'), "x = 'unterminated", ...
    sprintf('classdef Invalid\nproperties\n123\nend\nend')};
  for k = 1:numel(invalid)
    cases{end + 1} = invalid{k};
    expected(end + 1) = 0;
  end
  for k = 1:numel(cases)
    document = jsondecode(nelson.introspection.astparse(cases{k}, 'Source', 'text', 'Format', 'json'));
    assert(ast_contract_schema_valid(document, schema), sprintf('Invalid schema, seed %d, case %d', seed, k));
    ast_contract_check_tree(document);
    if expected(k) >= 0
      assert(document.complete == logical(expected(k)), sprintf('Unexpected completeness, case %d', k));
    end
    if ~document.complete
      assert(~isempty(document.diagnostics), sprintf('Missing diagnostics, case %d', k));
    end
  end
  disp(sprintf('PASS %d generated AST sources, seed %d', numel(cases), seed));
end

function value = expression(depth)
  atoms = {'x', 'y', '1', '0x2A', 'a(1)', 'c{2}'};
  operators = {' + ', ' - ', ' * ', ' .* '};
  if depth == 0 || randi(3) == 1
    value = atoms{randi(numel(atoms))};
  else
    value = ['(' expression(depth - 1) operators{randi(numel(operators))} ...
      expression(depth - 1) ')'];
  end
end
