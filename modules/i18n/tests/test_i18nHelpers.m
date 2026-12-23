%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
srcDir = [tempname(), '/'];
mkdir(srcDir);
cleanupSrcDir = onCleanup(@() rmdir(srcDir, 's')); %#ok<NLS0004>
%=============================================================================
cppLines = {'#include "Error.hpp"'; ...
  'void f()'; ...
  '{'; ...
  '    const char* a = _("hello from cpp");'; ...
  '    Error("Nelson:test:alpha", "alpha template");'; ...
  '    Error("Nelson:test:dup", "first template");'; ...
  '    Warning("Nelson:test:dup", "second template");'; ...
  '}'};
filewrite([srcDir, 'sample.cpp'], strjoin(cppLines, newline()));
mLines = {'function y = sample(x)'; ...
  '  msg = _(''hello from m'');'; ...
  '  y = x'';'; ...
  '  error(''Nelson:test:beta'', ''beta template'');'; ...
  'end'};
filewrite([srcDir, 'sample.m'], strjoin(mLines, newline()));
%=============================================================================
uiJson = [tempname(), '.json'];
i18nHelpers('extractUI', srcDir, uiJson);
uiContent = fileread(uiJson);
asserts.istrue(contains(uiContent, '"hello from cpp"'));
asserts.istrue(contains(uiContent, '"hello from m"'));
asserts.isfalse(contains(uiContent, 'alpha template'));
%=============================================================================
% web desktop sources: t('...') and tf('...') literals are harvested
tsDir = [srcDir, 'web_gui/frontend/src/'];
mkdir(tsDir);
crlf = char([13 10]);
tsLines = {'const a = t(''hello from tsx'');'; ...
  'const b = tf(''%1 from tf'', n);'; ...
  'const c = t('; ...
  '  ''hello on next line'''; ...
  ');'; ...
  'const d = shift(''not harvested'');'; ...
  'const e = obj.t(''member not harvested'');'};
filewrite([tsDir, 'sample.tsx'], strjoin(tsLines, crlf));
tsJson = [tempname(), '.json'];
i18nHelpers('extractUI', srcDir, tsJson);
tsContent = fileread(tsJson);
asserts.istrue(contains(tsContent, '"hello from tsx"'));
asserts.istrue(contains(tsContent, '"%1 from tf"'));
asserts.istrue(contains(tsContent, '"hello on next line"'));
asserts.isfalse(contains(tsContent, 'not harvested'));
%=============================================================================
errorsJson = [tempname(), '.json'];
i18nHelpers('extractErrors', srcDir, errorsJson);
errorsContent = fileread(errorsJson);
asserts.istrue(contains(errorsContent, '"Nelson:test:alpha": "alpha template"'));
asserts.istrue(contains(errorsContent, '"Nelson:test:beta": "beta template"'));
% an identifier mapped to several distinct templates is dropped (overloaded)
asserts.isfalse(contains(errorsContent, 'Nelson:test:dup'));
%=============================================================================
% reportDuplicates: same-module identifiers sharing one template are grouped.
dupErrors = [tempname(), '.json'];
dupLines = {'{'; ...
  '  "Nelson:mod:idOne": "%s expected.",'; ...
  '  "Nelson:mod:idTwo": "%s expected.",'; ...
  '  "Nelson:mod:other": "something else.",'; ...
  '  "Nelson:another:solo": "%s expected."'; ...
  '}'};
filewrite(dupErrors, strjoin(dupLines, newline()));
dupReport = [tempname(), '.txt'];
nbGroups = i18nHelpers('reportDuplicates', dupErrors, dupReport);
% only the two Nelson:mod ids share a template within the same module
asserts.isequal(nbGroups, 1);
reportContent = fileread(dupReport);
asserts.istrue(contains(reportContent, 'MODULE mod | TEMPLATE %s expected.'));
asserts.istrue(contains(reportContent, 'Nelson:mod:idOne'));
asserts.istrue(contains(reportContent, 'Nelson:mod:idTwo'));
% the cross-module solo id and the distinct-template id are not reported
asserts.isfalse(contains(reportContent, 'Nelson:another:solo'));
asserts.isfalse(contains(reportContent, 'Nelson:mod:other'));
%=============================================================================
rmfile(uiJson);
rmfile(errorsJson);
rmfile(dupErrors);
rmfile(dupReport);
%=============================================================================
invalidJson = [srcDir, 'not_a_dir/output.json'];
cmd = ['i18nHelpers(''extractUI'', ''', srcDir, ''', ''', invalidJson, ''')'];
asserts.checkerror(cmd, ['Cannot open output file: ', invalidJson]);
%=============================================================================
% 'namespace': keep only the keys with a given prefix (in place).
nsJson = [tempname(), '.json'];
filewrite(nsJson, ['{', newline(), ...
  '  "Nelson:mymod:one": "a",', newline(), ...
  '  "Nelson:mymod:two": "b",', newline(), ...
  '  "Nelson:other:three": "c"', newline(), '}', newline()]);
i18nHelpers('namespace', nsJson, 'Nelson:mymod:');
nsContent = fileread(nsJson);
asserts.istrue(contains(nsContent, 'Nelson:mymod:one'));
asserts.istrue(contains(nsContent, 'Nelson:mymod:two'));
asserts.isfalse(contains(nsContent, 'Nelson:other:three'));
rmfile(nsJson);
%=============================================================================
% 'register'/'unregister': [status, message] form, no error raised.
[st, msg] = i18nHelpers('register', 'nomodule_i18n_test', tempdir());
asserts.istrue(st);
asserts.isequal(msg, '');
[st2, msg2] = i18nHelpers('unregister', 'nomodule_i18n_test');
asserts.istrue(st2);
asserts.isequal(msg2, '');
%=============================================================================
% a text displayed by a .m file is kept, even when an error has the same template
root = [tempdir(), 'i18n_dedup_', char(randi([97, 122], 1, 8))];
mkdir(root);
filewrite([root, '/shown.m'], 'disp(_(''Same text.''));');
filewrite([root, '/raised.m'], 'error(''Nelson:a:b'', ''Only an error.'');');
ui = [root, '/ui.json'];
errors = [root, '/errors.json'];
filewrite(ui, '{"Only an error.": "", "Same text.": ""}');
filewrite(errors, '{"Nelson:a:b": "Only an error.", "Nelson:a:c": "Same text."}');
i18nHelpers('dedup', ui, errors, root);
txt = fileread(ui);
asserts.istrue(contains(txt, 'Same text.'));
asserts.isfalse(contains(txt, 'Only an error.'));
rmdir(root, 's');
%=============================================================================
