%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
%=============================================================================
% NFlow.validateLibrary: every block library manifest of the repository is a
% valid nflow-3 library, and an invalid one gets precise diagnostics (a JSON
% pointer and a message).
%=============================================================================
function has = local_has(diagnostics, path, text)
  has = false;
  for k = 1:numel(diagnostics)
    if strcmp(diagnostics(k).path, path) && ~isempty(strfind(diagnostics(k).message, text))
      has = true;
      return
    end
  end
end
%=============================================================================
function manifests = local_manifests(root)
  manifests = {};
  if ~isfolder(root)
    return
  end
  entries = dir(root);
  for k = 1:numel(entries)
    f = [root, '/', entries(k).name, '/library.json'];
    if entries(k).isdir && ~any(strcmp(entries(k).name, {'.', '..'})) && isfile(f)
      manifests{end + 1} = f; %#ok<AGROW>
    end
  end
end
%=============================================================================
function f = local_write(text)
  f = [tempname(), '_library.json'];
  fid = fopen(f, 'wt');
  fwrite(fid, text);
  fclose(fid);
end
%=============================================================================
% Every shipped library, and the example plugin libraries, are valid.
files = local_manifests([modulepath('nflow_blocks'), '/libraries']);
assert_istrue(numel(files) >= 18);
if ismodule('nflow_gui')
  files = [files, local_manifests([modulepath('nflow_gui'), '/examples/libraries'])];
end
problems = {};
for k = 1:numel(files)
  [tf, d] = NFlow.validateLibrary(files{k});
  if ~tf
    for j = 1:numel(d)
      problems{end + 1} = sprintf('%s %s: %s', files{k}, d(j).path, d(j).message); %#ok<AGROW>
    end
  end
end
if ~isempty(problems)
  error('%d problem(s):\n%s', numel(problems), strjoin(problems, newline));
end
%=============================================================================
% The folder that holds a library.json is accepted as well as the file.
assert_istrue(NFlow.validateLibrary([modulepath('nflow_blocks'), '/libraries/math']));
%=============================================================================
% A deliberately invalid manifest: the schema findings.
text = ['{"id": "custom.bad", "format": "nflow-2", "color": "red", "blocks": [', ...
  '{"type": "a", "label": "A", "phases": ["OUTPUT", "LATER"], "width": 0, ', ...
  ' "inputs": [{"x": 0, "y": 10, "side": "middle"}], "colour": 1},', ...
  '{"label": "No type"},', ...
  '{"type": "b", "label": "B", "paramSpecs": {"Mode": {"kind": "choice"}, ', ...
  '  "Op": {"kind": "enum"}, "Name": {"kind": "string", "allowNumber": "yes"}, "Tag": {}}},', ...
  '{"type": "c", "label": "C", "render": {"type": "image"}},', ...
  '{"type": "d", "label": "D", "render": {"type": "svg", "src": "d.svg"}},', ...
  '{"type": "e", "label": "E", "render": {"type": "math", "formula": "x", "size": 3}}', ...
  ']}'];
[tf, diagnostics] = NFlow.validateLibrary(local_write(text));
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/format', 'expected "nflow-3", got "nflow-2"'));
assert_istrue(local_has(diagnostics, '', 'unknown key ''color'''));
assert_istrue(local_has(diagnostics, '/blocks/0/phases/1', '"LATER" is not one of'));
assert_istrue(local_has(diagnostics, '/blocks/0/width', 'greater than 0'));
assert_istrue(local_has(diagnostics, '/blocks/0/inputs/0/side', '"middle" is not one of'));
assert_istrue(local_has(diagnostics, '/blocks/0', 'unknown key ''colour'''));
assert_istrue(local_has(diagnostics, '/blocks/1', 'missing required key ''type'''));
% A paramSpec or a render descriptor is told apart by its kind or its type:
% the findings are those of the form it names.
assert_istrue(local_has(diagnostics, '/blocks/2/paramSpecs/Mode/kind', '"choice" is not one of: "expression", "boolean", "string", "enum"'));
assert_istrue(local_has(diagnostics, '/blocks/2/paramSpecs/Op', 'missing required key ''values'''));
assert_istrue(local_has(diagnostics, '/blocks/2/paramSpecs/Name/allowNumber', 'expected a boolean'));
assert_istrue(local_has(diagnostics, '/blocks/2/paramSpecs/Tag', 'missing required key ''kind'''));
assert_istrue(local_has(diagnostics, '/blocks/3/render', 'missing required key ''src'''));
assert_istrue(local_has(diagnostics, '/blocks/4/render/type', '"svg" is not one of: "image", "math"'));
assert_istrue(local_has(diagnostics, '/blocks/5/render', 'unknown key ''size'''));
%=============================================================================
% What a schema cannot express.
text = ['{"id": "custom.rules", "format": "nflow-3", "blocks": [', ...
  '{"type": "a", "label": "A", "outputs": [{"name": "y"}, {"name": "y"}]},', ...
  '{"type": "a", "label": "A again"},', ...
  '{"type": "r", "label": "R", "acausal": true, "domain": "electrical", ', ...
  ' "physicalPins": [{"name": "p"}, {"name": "p"}]},', ...
  '{"type": "g", "label": "G", "acausal": true},', ...
  '{"type": "h", "label": "H", "physicalPins": [{"name": "p"}]},', ...
  '{"type": "s", "label": "S", "defaultParams": {"Mode": "up", "Gain": 2, "Show": "maybe", "Op": "ge"}, ', ...
  ' "paramSpecs": {"Mode": {"kind": "enum", "values": ["up", "down"]}, "Gain": {"kind": "expression"}, ', ...
  '  "Show": {"kind": "boolean"}, "Op": {"kind": "enum", "values": [">=", "<="]}}}', ...
  ']}'];
[tf, diagnostics] = NFlow.validateLibrary(local_write(text));
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/blocks/0/outputs/1/name', 'two output ports share the name ''y'''));
assert_istrue(local_has(diagnostics, '/blocks/1/type', 'two blocks share the type ''a'''));
assert_istrue(local_has(diagnostics, '/blocks/2/physicalPins/1/name', 'two physical pins share the name ''p'''));
assert_istrue(local_has(diagnostics, '/blocks/3', 'an acausal block declares its physicalPins'));
assert_istrue(local_has(diagnostics, '/blocks/4/physicalPins', 'acausal block'));
assert_istrue(local_has(diagnostics, '/blocks/5/defaultParams/Show', 'default value: '));
assert_istrue(local_has(diagnostics, '/blocks/5/defaultParams/Op', 'expected one of ''>='', ''<='''));
assert_isequal(numel(diagnostics), 7);
%=============================================================================
% A structure holding a manifest, and the display without an output.
lib = struct('id', 'custom.struct', 'format', 'nflow-3', 'blocks', {{}});
assert_istrue(NFlow.validateLibrary(lib));
txt = evalc('NFlow.validateLibrary(lib);');
assert_istrue(contains(txt, 'library: valid nflow-3 block library.'));
txt = evalc('NFlow.validateLibrary(struct(''id'', ''x'', ''blocks'', {{}}));');
assert_istrue(contains(txt, 'library: 1 problem(s).'));
assert_istrue(contains(txt, '/: missing required key ''format'''));
%=============================================================================
% A file that is not JSON, and a library that does not exist.
[tf, diagnostics] = NFlow.validateLibrary(local_write('{"id": "x",'));
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '', 'invalid JSON'));
id = '';
try
  NFlow.validateLibrary([tempname(), '_none']);
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:libraryNotFound');
%=============================================================================
% oneOf: a value that matches two forms, and a value that matches none when
% the forms have no discriminating property (the closest form reports).
found = jsondecode(nelson.nflow.internal.validateLibrary('1', '{"oneOf": [{"type": "number"}, {"type": "integer"}]}'));
assert_isequal(found.message, 'matches more than one of the allowed forms');
found = jsondecode(nelson.nflow.internal.validateLibrary('"x"', ...
  '{"oneOf": [{"type": "number"}, {"type": "boolean", "const": true}]}'));
assert_isequal(found.message, 'expected a number, got a string');
%=============================================================================
