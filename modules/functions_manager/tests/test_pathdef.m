%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 1-->
%=============================================================================
p = pathdef();
asserts.istrue(ischar(p));
asserts.istrue(contains(p, 'functions'));
%=============================================================================
first = [tempdir(), 'first folder'];
last = [tempdir(), 'last folder'];
p = strsplit(pathdef({first}, {last}), pathsep());
k = find(strcmp(p, first));
asserts.istrue(~isempty(k) && k <= 2);
asserts.isequal(p{end}, last);
asserts.isequal(sum(strcmp(p, first)), 1);
asserts.isfalse(contains(pathdef({}, {}), first));
%=============================================================================
asserts.checkerror('pathdef(1, {})', sprintf(_('Wrong type for argument #%d: %s expected.'), 1, 'cell array of character vectors'));
asserts.checkerror('pathdef({})', _('Not enough input arguments.'));
%=============================================================================
