%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% Single quotes group the text of a command argument and are removed.
%=============================================================================
global QUOTED_COMMAND_ARGS
%=============================================================================
checkArgs('abc ''a b''', {'abc', 'a b'});
checkArgs('-a ''b c'' d', {'-a', 'b c', 'd'});
checkArgs('a''b c''d', {'ab cd'});
checkArgs('a''b''''c''', {'ab''c'});
checkArgs('a''''b', {'ab'});
checkArgs('abc ''''', {'abc', ''});
checkArgs('a ''x;y,z%t''; x = 1;', {'a', 'x;y,z%t'});
checkArgs('a ''b c''% comment', {'a', 'b c'});
checkArgs('a "b c"', {'a', '"b', 'c"'});
checkArgs('a f(''x y'', ''z'')', {'a', 'f(''x y'', ''z'')'});
checkArgs('a {''b'' ''c''}', {'a', '{''b'' ''c''}'});
for code = {'a it''s', 'a b''', 'ab'''}
  hasError = false;
  try
    eval(['captureQuotedArgs ', code{1}]);
  catch
    hasError = true;
  end
  asserts.istrue(hasError);
end
%=============================================================================
% a folder whose name has a space
folder = [tempname(), ' a b'];
mkdir(folder);
here = pwd();
cleaner = onCleanup(@() rmdir(folder, 's'));
eval(['cd ''', folder, '''']);
there = pwd();
eval(['cd ''', here, ''' % back']);
asserts.isequal(pwd(), here);
asserts.isequal(strrep(there, '\', '/'), strrep(folder, '\', '/'));
clear cleaner;
%=============================================================================
function checkArgs(text, expected)
  global QUOTED_COMMAND_ARGS
  eval(['captureQuotedArgs ', text]);
  asserts.isequal(QUOTED_COMMAND_ARGS, expected);
end
%=============================================================================
function captureQuotedArgs(varargin)
  global QUOTED_COMMAND_ARGS
  QUOTED_COMMAND_ARGS = varargin;
end
%=============================================================================
