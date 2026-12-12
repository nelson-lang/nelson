%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
try
  clipboard('copy', 'probe');
  available = true;
catch
  % no clipboard here (no desktop session, no clipboard tool)
  available = false;
end
skip_testsuite(~available, 'no system clipboard');
%=============================================================================
clipboard('copy', 'hello world');
asserts.isequal(clipboard('paste'), 'hello world');
% numbers and logical values as mat2str writes them
clipboard('copy', [1 2; 3 4]);
asserts.isequal(clipboard('paste'), '[1 2;3 4]');
clipboard('copy', pi);
asserts.isequal(clipboard('paste'), '3.14159265358979');
clipboard('copy', int8([1 -2]));
asserts.isequal(clipboard('paste'), '[1 -2]');
clipboard('copy', true);
asserts.isequal(clipboard('paste'), 'true');
clipboard('copy', [1.5 NaN Inf]);
asserts.isequal(clipboard('paste'), '[1.5 NaN Inf]');
% a string, line breaks and characters beyond ASCII
clipboard('copy', "a string");
asserts.isequal(clipboard('paste'), 'a string');
clipboard('copy', sprintf('line1\nline2'));
asserts.isequal(clipboard('paste'), sprintf('line1\nline2'));
clipboard('copy', char([104 8364 108 108 111 32 252]));
asserts.isequal(double(clipboard('paste')), [104 8364 108 108 111 32 252]);
% empty text leaves the clipboard as it was
clipboard('copy', 'kept');
clipboard('copy', '');
asserts.isequal(clipboard('paste'), 'kept');
asserts.isequal(class(clipboard('paste')), 'char');
%=============================================================================
msg = 'Data to copy must be a numeric array, a character vector or a string scalar.';
assert_checkerror('clipboard(''copy'', [''ab''; ''cd''])', msg, 'Nelson:clipboard:invalidData');
assert_checkerror('clipboard(''copy'', {1})', msg, 'Nelson:clipboard:invalidData');
msg = 'clipboard requires two input arguments to copy.';
assert_checkerror('clipboard(''copy'')', msg, 'Nelson:clipboard:notEnoughCopyInputs');
msg = 'Usage: clipboard(''copy'', data) or contents = clipboard(''paste'').';
assert_checkerror('clipboard(''bogus'', 1)', msg, 'Nelson:clipboard:invalidAction');
assert_checkerror('clipboard(3)', msg, 'Nelson:clipboard:invalidAction');
%=============================================================================
