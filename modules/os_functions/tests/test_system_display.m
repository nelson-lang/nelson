%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the output is displayed when it is not returned
command = 'echo nelson_output';
shown = evalc('status = system(command);');
asserts.isequal(status, 0);
asserts.istrue(contains(shown, 'nelson_output'));
shown = evalc('[status, output] = system(command);');
asserts.isfalse(contains(shown, 'nelson_output'));
asserts.istrue(contains(output, 'nelson_output'));
%=============================================================================
