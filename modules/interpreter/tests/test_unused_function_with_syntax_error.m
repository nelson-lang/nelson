%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a file with a syntax error only raises an error when it is called
folder = [tempname(), '/'];
mkdir(folder);
filewrite([folder, 'lazybadsyntax.m'], ["function r = lazybadsyntax()"; "  r = [1 2;"; "  if ("; "end"]);
filewrite([folder, 'lazymain.m'], ["function r = lazymain(tf)"; "  r = 2;"; "  if tf"; "    r = lazybadsyntax();"; "  end"; "end"]);
addpath(folder);
asserts.isequal(lazymain(false), 2);
raised = false;
try
  lazymain(true);
catch
  raised = true;
end
asserts.istrue(raised);
rmpath(folder);
%=============================================================================
