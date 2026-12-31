%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the destination path contains a space
TEST_DIR = [tempname(), ' f2c'];
mkdir(TEST_DIR);
copyfile([modulepath('f2c', 'tests'), '/multi_units.f'], [TEST_DIR, '/multi_units.f'])
[r, msg] = f2c([TEST_DIR, '/multi_units.f'], TEST_DIR);
asserts.istrue(r);
txt = fileread([TEST_DIR, '/multi_units.c']);
% every subroutine and function is exported
expected = {'int first_(', 'int second_(', 'integer ifun_(', 'doublereal dfun_(', ...
  'logical lfun_(', 'VOID cfun_(', 'VOID sfun_(', 'longint big_(', 'int other_('};
for k = 1:numel(expected)
  lines = regexp(txt, '^EXPORTSYMBOL [^\n]*', 'match', 'lineanchors');
  asserts.istrue(any(contains(lines, expected{k})));
end
% a trailing separator is accepted
r = f2c([TEST_DIR, '/multi_units.f'], [TEST_DIR, '/']);
asserts.istrue(r);
% errors are reported, the next call still works
[r, msg] = f2c([TEST_DIR, '/multi_units.f'], TEST_DIR, '-unknown');
asserts.isfalse(r);
asserts.istrue(~isempty(msg));
bad = [TEST_DIR, '/bad.f'];
fw = fopen(bad, 'w');
fprintf(fw, '      SUBROUTINE X(\n');
fclose(fw);
r = f2c(bad, TEST_DIR);
asserts.isfalse(r);
for k = 1:20
  [r, msg] = f2c([TEST_DIR, '/multi_units.f'], TEST_DIR);
  asserts.istrue(r);
end
asserts.isequal(fileread([TEST_DIR, '/multi_units.c']), txt);
% a crash of the translator is an error, the next call still works
% (WebAssembly cannot catch it)
if ~iswasm()
  deep = [TEST_DIR, '/deep.f'];
  fw = fopen(deep, 'w');
  fprintf(fw, '      SUBROUTINE DEEP(X)\n      X = X\n');
  for k = 1:2000
    fprintf(fw, '     $ %s\n', repmat('+X', 1, 25));
  end
  fprintf(fw, '      END\n');
  fclose(fw);
  for k = 1:3
    [r, msg] = f2c(deep, TEST_DIR, '-NC3000');
    asserts.isfalse(r);
    asserts.istrue(contains(msg, 'internal error'));
    asserts.isfalse(isfile([TEST_DIR, '/deep.c']));
  end
end
r = f2c([TEST_DIR, '/multi_units.f'], TEST_DIR);
asserts.istrue(r);
asserts.isequal(fileread([TEST_DIR, '/multi_units.c']), txt);
rmdir(TEST_DIR, 's');
%=============================================================================
