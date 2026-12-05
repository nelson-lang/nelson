%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% notebook() opens the editor, notebook(filename) runs the document
asserts.isequal(nargin('notebook'), -1);
asserts.isequal(nargout('notebook'), 1);
%=============================================================================
% A plain .m script runs as a single cell.
f1 = [tempdir(), 'test_ls_plain_', createGUID(), '.m'];
fw = fopen(f1, 'wt');
fwrite(fw, 'ls_plain_var = 40 + 2;');
fclose(fw);
tf = notebook(f1);
asserts.istrue(tf);
asserts.isequal(ls_plain_var, 42);
%=============================================================================
% A marked Notebook .m runs only its [code] sections (text/heading skipped).
f2 = [tempdir(), 'test_ls_marked_', createGUID(), '.m'];
content = sprintf('%%%% [text]\nthis text is never evaluated as code\n%%%% [code]\nls_marked_var = 6 * 7;\n');
fw = fopen(f2, 'wt');
fwrite(fw, content);
fclose(fw);
notebook(f2);
asserts.isequal(ls_marked_var, 42);
%=============================================================================
% A native .nlx container: evaluate the code cells of document.json.
d = [tempdir(), 'test_ls_nlx_', createGUID()];
mkdir(d);
fw = fopen([d, '/document.json'], 'wt');
fwrite(fw, '{"blocks":[{"type":"heading","props":{}},{"type":"codecell","props":{"code":"ls_nlx_var = 21 * 2;"}}]}');
fclose(fw);
fw = fopen([d, '/manifest.json'], 'wt');
fwrite(fw, '{"format":"nelson-notebook","version":1}');
fclose(fw);
nlx = [tempdir(), 'test_ls_', createGUID(), '.nlx'];
odir = pwd();
cd(d);
zip(nlx, '*.json');
cd(odir);
notebook(nlx);
asserts.isequal(ls_nlx_var, 42);
%=============================================================================
% run() on a .nlx delegates to the notebook module.
run(nlx);
asserts.isequal(ls_nlx_var, 42);
%=============================================================================
% Control values are assigned before the code cells run.
d = [tempdir(), 'test_ls_nlx_ctrl_', createGUID()];
mkdir(d);
doc = ['{"blocks":[', ...
  '{"type":"slider","props":{"varName":"ls_freq","value":3}},', ...
  '{"type":"checkbox","props":{"varName":"ls_filled","checked":true}},', ...
  '{"type":"textfield","props":{"varName":"ls_label","value":"say \"42\""}},', ...
  '{"type":"dropdown","props":{"varName":"ls_map","value":"turbo"}},', ...
  '{"type":"filebrowser","props":{"varName":"ls_file","value":""}},', ...
  '{"type":"runbutton","props":{"caption":"Run","runMode":"section"}},', ...
  '{"type":"codecell","props":{"code":"ls_ctrl_var = 2 * ls_freq;"}}]}'];
fw = fopen([d, '/document.json'], 'wt');
fwrite(fw, doc);
fclose(fw);
nlx = [tempdir(), 'test_ls_ctrl_', createGUID(), '.nlx'];
odir = pwd();
cd(d);
zip(nlx, '*.json');
cd(odir);
notebook(nlx);
asserts.isequal(ls_ctrl_var, 6);
asserts.isequal(ls_filled, true);
asserts.isequal(ls_label, "say ""42""");
asserts.isequal(ls_map, "turbo");
asserts.isequal(ls_file, "");
%=============================================================================
% A variable selector aliases a variable created by a code cell above it.
d = [tempdir(), 'test_ls_nlx_alias_', createGUID()];
mkdir(d);
doc = ['{"blocks":[', ...
  '{"type":"codecell","props":{"code":"ls_source = magic(3);"}},', ...
  '{"type":"varselect","props":{"varName":"ls_alias","value":"ls_source"}},', ...
  '{"type":"slider","props":{"varName":"ls_gain","value":2}},', ...
  '{"type":"codecell","props":{"code":"ls_alias_var = ls_gain * sum(ls_alias(:));"}}]}'];
fw = fopen([d, '/document.json'], 'wt');
fwrite(fw, doc);
fclose(fw);
nlx = [tempdir(), 'test_ls_alias_', createGUID(), '.nlx'];
odir = pwd();
cd(d);
zip(nlx, '*.json');
cd(odir);
clear('ls_source', 'ls_alias');
notebook(nlx);
asserts.isequal(ls_alias, magic(3));
asserts.isequal(ls_alias_var, 90);
%=============================================================================
% A marked .m keeps its controls as `%% [block]` lines.
f3 = [tempdir(), 'test_ls_marked_ctrl_', createGUID(), '.m'];
content = ['%% [block] {"type":"numberfield","props":{"varName":"ls_n","value":5}}', newline, ...
  '%% [code]', newline, 'ls_marked_ctrl_var = ls_n + 1;', newline];
fw = fopen(f3, 'wt');
fwrite(fw, content);
fclose(fw);
notebook(f3);
asserts.isequal(ls_marked_ctrl_var, 6);
%=============================================================================
% A missing document is an error.
R = false;
try
  notebook([tempdir(), createGUID(), '.nlx']);
catch
  R = true;
end
asserts.istrue(R);
%=============================================================================
