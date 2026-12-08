%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
diagram_names = {'test_Abs', 'test_Gain', 'test_MinMax_max', 'test_MinMax_min', 'test_Product', ...
  'test_Sum', 'test_Math', 'test_Rounding', 'test_Signum', ...
  'test_Sqrt', 'test_Trigonometry', ...
  ... % Dynamic-port variants (two-input / two-output) and vector reductions
  ... % (decomposed into scalar Sum / Product blocks by the vector-expansion pass).
  'test_Trigonometry_atan2', 'test_Trigonometry_sincos', ...
  'test_Math_pow', 'test_Math_mod', ...
  'test_Sum_reduce', 'test_Product_reduce', 'test_DotProduct', 'test_crossProduct', ...
  'test_Lookup_1D', 'test_Lookup_2D', 'test_Lookup_3D', 'test_LookupNDDirect'};
nflow_codegen_check_golden('math', diagram_names);
%=============================================================================
