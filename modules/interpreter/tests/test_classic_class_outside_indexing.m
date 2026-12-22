%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the built-in indexing inside methods applies to the classes outside the installation folder
root = [tempdir(), createGUID()];
mkdir(root);
copyfile([fileparts(mfilename('fullpath')), '/classic_overloaded_paren'], root);
addpath(root);
obj = ClassicOverloadedParen([5 6 7]);
asserts.isequal(obj(2), 'item6');
asserts.isequal(classicOverloadedParenRead(obj, 2), 'item6');
%=============================================================================
% a function file called from a method uses the overloaded indexing
asserts.isequal(readThroughFunction(obj, 3), 'item7');
%=============================================================================
% the code of the class keeps the built-in indexing, also in its anonymous functions
asserts.isequal(readInside(obj), 'ClassicOverloadedParen');
asserts.isequal(readThroughHandle(obj), 'ClassicOverloadedParen');
%=============================================================================
% a function that shares its name with a method still calls itself
C = [2 1i; -1i 3];
asserts.isequal(full(kronOfMatrices(obj, speye(2), C)), [C, zeros(2); zeros(2), C]);
%=============================================================================
clear obj
rmpath(root);
rmdir(root, 's');
%=============================================================================
