%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% empty cell and matrix written on several lines
c = {
};
asserts.isequal(c, {});
s.c = {

};
asserts.isequal(s.c, {});
m = [
];
asserts.isequal(m, []);
m = [ % comment

];
asserts.isequal(m, []);
asserts.isequal({;}, {});
asserts.isequal([;], []);
asserts.isequal(numel({
}), 0);
c = {
1, 2;
3, 4;
};
asserts.isequal(c, {1, 2; 3, 4});
%=============================================================================
