%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
addpath([modulepath('interpreter', 'tests'), '/classdef']);
c = ClassdefCounter();
asserts.istrue(ismethod(c, 'increment'));
asserts.isfalse(ismethod(c, 'missingMethod'));
delete(c);
%=============================================================================
% class defined by an @class folder only
root = [tempdir(), createGUID()];
mkdir([root, '/@IsMethodClassic']);
filewrite([root, '/@IsMethodClassic/IsMethodClassic.m'], sprintf('function r = IsMethodClassic()\nr = class(struct(), ''IsMethodClassic'');\nend\n'));
filewrite([root, '/@IsMethodClassic/increment.m'], sprintf('function r = increment(r)\nend\n'));
addpath(root);
obj = IsMethodClassic();
asserts.istrue(ismethod(obj, 'increment'));
asserts.isfalse(ismethod(obj, 'missingMethod'));
asserts.istrue(ismethod('IsMethodClassic', 'increment'));
asserts.isfalse(ismethod(3, 'missingMethod'));
asserts.isfalse(ismethod('MissingClass', 'missingMethod'));
clear obj
rmpath(root);
rmdir(root, 's');
%=============================================================================
