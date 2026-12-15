%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
t = datetime(2020, 1, 1);
expected = datetime(2020, 1, 1, 1, 0, 0);
%=============================================================================
R = hours(1) + t;
asserts.istrue(isdatetime(R));
asserts.isequal(R, expected);
%=============================================================================
R = t + hours(1);
asserts.istrue(isdatetime(R));
asserts.isequal(R, expected);
%=============================================================================
R = [hours(1), minutes(30), seconds(-15)] + t;
asserts.istrue(isdatetime(R));
asserts.isequal(size(R), [1, 3]);
asserts.isequal(R, [expected, datetime(2020, 1, 1, 0, 30, 0), datetime(2019, 12, 31, 23, 59, 45)]);
%=============================================================================
R = t + [hours(1); days(2)];
asserts.istrue(isdatetime(R));
asserts.isequal(R, [expected; datetime(2020, 1, 3)]);
%=============================================================================
