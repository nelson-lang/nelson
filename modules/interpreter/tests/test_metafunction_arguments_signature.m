%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
addpath([modulepath('interpreter', 'tests'), '/arguments']);
descriptionMetadata = metafunction('arguments_metadata_descriptions');
asserts.isequal(descriptionMetadata.Description, ...
  'Metadata description first line: métadonnées.');
asserts.isequal(descriptionMetadata.DetailedDescription, ...
  sprintf('Metadata description first line: métadonnées.\nAdditional function help details.'));
undocumentedMetadata = metafunction('arguments_edge_default_eval');
asserts.isequal(undocumentedMetadata.Description, '');
asserts.isequal(undocumentedMetadata.DetailedDescription, '');
global arguments_default_eval_count
arguments_default_eval_count = 0;
metadata = metafunction('arguments_edge_default_eval');
asserts.isequal(arguments_default_eval_count, 0);
asserts.istrue(isa(metadata, 'meta.function'));
asserts.istrue(isa(metadata, 'nelson.metadata.MetaData'));
asserts.isequal(metadata.Name, 'arguments_edge_default_eval');
asserts.istrue(endsWith(metadata.FullPath, 'arguments_edge_default_eval.m'));
asserts.isequal(metadata.NamespaceName, '');

signature = metadata.Signature;
asserts.istrue(isa(signature, 'meta.callSignature'));
asserts.isequal(signature.DeclaredInputs, {'value'});
asserts.isequal(signature.ExecutionInputs, {'value'});
asserts.istrue(signature.HasInputValidation);
asserts.istrue(isa(signature.Inputs, 'meta.argument'));
asserts.isequal(signature.Inputs.Identifier.Name, 'value');
asserts.isequal(signature.Inputs.Required, false);
asserts.isequal(signature.Inputs.DefaultValue.Expression, 'arguments_default_eval_counter()');
asserts.isequal(arguments_default_eval_count, 0);
asserts.isequal(evaluate(signature.Inputs.DefaultValue), 1);
asserts.isequal(arguments_default_eval_count, 1);
asserts.isequal(signature.Outputs.Identifier.Name, 'value');

metadata = metafunction('arguments_validation_function');
signature = metadata.Signature;
asserts.isequal({signature.Inputs(1).Identifier.Name, signature.Inputs(2).Identifier.Name}, {'x', 'method'});
asserts.isequal([signature.Inputs.Required], [true, false]);
asserts.isequal(signature.Inputs(1).Validation.Class.Name, 'double');
asserts.isequal(signature.Inputs(1).Validation.Functions(1).Name, 'mustBeNumeric');
asserts.istrue(isa(signature.Inputs(1).Validation.Functions(1).Function, 'function_handle'));
feval(signature.Inputs(1).Validation.Functions(1).Function, [1 2]);
asserts.isequal(signature.Inputs(1).Validation.Size(1).Length, uint64(1));
asserts.istrue(signature.Inputs(1).Validation.Size(2).Unrestricted);
asserts.istrue(isa(signature.Inputs(1).Validation.Size(1), 'nelson.metadata.FixedDimension'));
asserts.istrue(isa(signature.Inputs(1).Validation.Size(2), 'nelson.metadata.UnrestrictedDimension'));
asserts.isequal(signature.Inputs(2).Validation.Functions(1).Name, 'mustBeMember');
asserts.isequal(signature.Inputs(2).Validation.Functions(1).ReferencedArguments.Name, 'method');
asserts.isequal(signature.Inputs(2).DefaultValue.Expression, '''linear''');
asserts.isequal(evaluate(signature.Inputs(2).DefaultValue), 'linear');
asserts.isequal(signature.Inputs(2).DefaultValue.evaluate(), 'linear');

metadata = metafunction('arguments_repeating_nv');
signature = metadata.Signature;
asserts.isequal(signature.DeclaredInputs, {'x'; 'opts'});
asserts.isequal(signature.ExecutionInputs, {'varargin'});
asserts.isequal(signature.RepeatingInputs.Identifier.Name, 'x');
asserts.istrue(signature.RepeatingInputs.Repeating);
asserts.isequal(signature.Inputs(1).Identifier.Name, 'x');
asserts.isequal(signature.Inputs(2).Identifier.Name, 'Scale');
asserts.istrue(signature.Inputs(1).Repeating);
asserts.istrue(signature.Inputs(2).NameValue);
asserts.isequal(signature.RepeatingInputs.SourceBlock, uint32(1));
asserts.isequal(signature.RepeatingInputs.SourceLine, uint32(12));
asserts.isequal(signature.NameValueInputs.Identifier.Name, 'Scale');
asserts.isequal(signature.NameValueInputs.Identifier.GroupName, 'opts');
asserts.istrue(signature.NameValueInputs.NameValue);
asserts.istrue(isempty(signature.NameValueInputs.SourceClass));
asserts.isequal(signature.NameValueInputs.SourceBlock, uint32(2));
asserts.isequal(signature.NameValueInputs.SourceLine, uint32(15));

metadata = metafunction('arguments_output_block_function');
signature = metadata.Signature;
asserts.istrue(signature.HasOutputValidation);
asserts.isequal(signature.Outputs.Identifier.Name, 'out');
asserts.isequal(signature.Outputs.SourceBlock, uint32(2));
asserts.isequal(signature.Outputs.SourceLine, uint32(18));

metadata = metafunction('isdeployed');
signature = metadata.Signature;
asserts.istrue(isempty(signature.Inputs));
asserts.istrue(isempty(signature.RepeatingInputs));
asserts.istrue(isempty(signature.NameValueInputs));
asserts.istrue(isempty(signature.Outputs) || isa(signature.Outputs, 'meta.argument'));
asserts.istrue(~signature.HasInputValidation);
asserts.istrue(~signature.HasOutputValidation);
asserts.isequal(signature.Coverage, 'complete');
asserts.isequal(signature.InputArity, int32(0));

nativeMetadata = metafunction('nelson.introspection.astversion');
asserts.isequal(nativeMetadata.FullPath, 'built-in');
asserts.isequal(nativeMetadata.NamespaceName, 'nelson.introspection');
asserts.isequal(metafunction('nelson.introspection.astversion', 'Arguments', {}).Name, nativeMetadata.Name);
asserts.isequal(metafunction('nelson.introspection.astversion', 'ArgumentTypes', {}).Name, nativeMetadata.Name);
asserts.isequal(nativeMetadata.Description, '');
asserts.isequal(nativeMetadata.DetailedDescription, '');
nativeSignature = nativeMetadata.Signature;
asserts.isequal(nativeSignature.InputArity, int32(0));
asserts.isequal(nativeSignature.OutputArity, int32(1));
asserts.isequal(nativeSignature.Coverage, 'partial');
parseMetadata = metafunction('nelson.introspection.astparse');
asserts.isequal(parseMetadata.Signature.Coverage, 'partial');
asserts.isequal({parseMetadata.Signature.Inputs(1).Identifier.Name, parseMetadata.Signature.Inputs(2).Identifier}, {'source', 'varargin'});
asserts.isequal({parseMetadata.Signature.Outputs(1).Identifier.Name, parseMetadata.Signature.Outputs(2).Identifier.Name}, {'tree', 'diagnostics'});
asserts.istrue(~parseMetadata.Signature.Inputs(2).Required);

variableNativeMetadata = metafunction('unique');
variableNativeSignature = variableNativeMetadata.Signature;
asserts.isequal(variableNativeSignature.InputArity, int32(-1));
asserts.isequal(variableNativeSignature.Coverage, 'unknown');

typedMetadata = metafunction('plus', 'ArgumentTypes', {'double', 'double'});
asserts.isequal(typedMetadata.Name, 'plus');
asserts.istrue(isa(typedMetadata.Signature, 'meta.callSignature'));
valueMetadata = metafunction('plus', 'Arguments', {1, 2});
asserts.isequal(valueMetadata.Name, 'plus');
asserts.checkerror("metafunction('plus', 'ArgumentTypes', 1)", ...
  "ArgumentTypes must contain strings.");

rmpath([modulepath('interpreter', 'tests'), '/arguments']);
clear global arguments_default_eval_count

addpath([modulepath('interpreter', 'tests'), '/classdef']);
staticMethod = metafunction('ClassdefBase.baseStatic');
asserts.isequal(staticMethod.Name, 'baseStatic');
asserts.istrue(staticMethod.Static);
asserts.isequal(staticMethod.Name, metafunction('ClassdefBase/baseStatic').Name);
methodDescriptionMetadata = metafunction('MetadataDescriptionClass/describe');
asserts.isequal(methodDescriptionMetadata.Description, ...
  'Method metadata description first line.');
asserts.isequal(methodDescriptionMetadata.DetailedDescription, ...
  sprintf('Method metadata description first line.\nAdditional method help details.'));
methodDescriptionClassMetadata = metaclass('MetadataDescriptionClass');
methodDescriptionMethods = {methodDescriptionClassMetadata.MethodDetails.Name};
methodDescriptionDetail = methodDescriptionClassMetadata.MethodDetails( ...
  find(strcmp(methodDescriptionMethods, 'describe')));
asserts.isequal(methodDescriptionDetail.Description, methodDescriptionMetadata.Description);
asserts.isequal(methodDescriptionDetail.DetailedDescription, ...
  methodDescriptionMetadata.DetailedDescription);
methodMetadata = metafunction('ClassdefOverloadDispatch/isnan');
asserts.istrue(isa(methodMetadata, 'meta.method'));
asserts.isequal(methodMetadata.Name, 'isnan');
asserts.isequal(methodMetadata.DefiningClass.Name, 'ClassdefOverloadDispatch');
asserts.istrue(isa(methodMetadata.DefiningClass, 'nelson.metadata.Class'));
asserts.istrue(any(strcmp(fieldnames(methodMetadata.DefiningClass), 'MethodList')));
asserts.istrue(any(strcmp({methodMetadata.DefiningClass.MethodList.Name}, 'isnan')));
asserts.istrue(isa(methodMetadata, 'nelson.metadata.MetaData'));
asserts.istrue(endsWith(methodMetadata.FullPath, 'ClassdefOverloadDispatch.m'));
asserts.istrue(~methodMetadata.Static);
asserts.isequal(methodMetadata.Signature.Inputs.Identifier.Name, 'obj');
valueMethodMetadata = metafunction('isnan', 'Arguments', {ClassdefOverloadDispatch(1)});
asserts.istrue(isa(valueMethodMetadata, 'meta.method'));
asserts.isequal(valueMethodMetadata.DefiningClass.Name, 'ClassdefOverloadDispatch');
typedMethodMetadata = metafunction('isnan', 'ArgumentTypes', {'ClassdefOverloadDispatch'});
asserts.isequal(typedMethodMetadata.DefiningClass.Name, valueMethodMetadata.DefiningClass.Name);
asserts.isequal(typedMethodMetadata.Signature.Inputs.Identifier.Name, ...
  valueMethodMetadata.Signature.Inputs.Identifier.Name);
overloadClassMetadata = metaclass('ClassdefOverloadDispatch');
methodNames = {overloadClassMetadata.MethodDetails.Name};
isnanMetadata = overloadClassMetadata.MethodDetails(find(strcmp(methodNames, 'isnan')));
asserts.isequal(isnanMetadata.Signature.Inputs.Identifier.Name, methodMetadata.Signature.Inputs.Identifier.Name);

staticMethodMetadata = metafunction('ClassdefStaticMultiOutput/split');
asserts.istrue(isa(staticMethodMetadata, 'meta.method'));
asserts.istrue(staticMethodMetadata.Static);
asserts.isequal(staticMethodMetadata.Signature.Inputs.Identifier.Name, 'value');
asserts.isequal({staticMethodMetadata.Signature.Outputs(1).Identifier.Name, staticMethodMetadata.Signature.Outputs(2).Identifier.Name, staticMethodMetadata.Signature.Outputs(3).Identifier.Name}, {'a', 'b', 'c'});
staticClassMetadata = metaclass('ClassdefStaticMultiOutput');
methodNames = {staticClassMetadata.MethodDetails.Name};
splitMetadata = staticClassMetadata.MethodDetails(find(strcmp(methodNames, 'split')));
asserts.isequal({splitMetadata.Signature.Outputs(1).Identifier.Name, splitMetadata.Signature.Outputs(2).Identifier.Name, splitMetadata.Signature.Outputs(3).Identifier.Name}, ...
  {staticMethodMetadata.Signature.Outputs(1).Identifier.Name, staticMethodMetadata.Signature.Outputs(2).Identifier.Name, staticMethodMetadata.Signature.Outputs(3).Identifier.Name});
rmpath([modulepath('interpreter', 'tests'), '/classdef']);

metadataDirectory = tempname();
mkdir(metadataDirectory);
metadataCleanup = onCleanup(@() rmdir(metadataDirectory, 's')); %#ok<NLS0004>
metadataFile = fullfile(metadataDirectory, 'metadata_scope_fixture.m');
filewrite(metadataFile, [ ...
  "function y = metadata_scope_fixture(x)"; ...
  "  error('Must not execute.');"; ...
  "end"; ...
  "function z = normalize_local(value)"; ...
  "% Local description."; ...
  "arguments"; ...
  "  value = error('Default must not execute.');"; ...
  "end"; ...
  "z = value;"; ...
  "end"]);
addpath(metadataDirectory);
localMetadata = metafunction('metadata_scope_fixture>normalize_local');
assert_isequal(localMetadata.Name, 'normalize_local');
assert_istrue(isa(localMetadata, 'meta.function'));
assert_isequal(strrep(localMetadata.FullPath, char(92), '/'), strrep(metadataFile, char(92), '/'));
assert_isequal(localMetadata.Description, 'Local description.');
assert_isequal(localMetadata.Signature.Inputs.Identifier.Name, 'value');
assert_isequal(localMetadata.Signature.Inputs.DefaultValue.Expression, ...
  ['error(' char(39) 'Default must not execute.' char(39) ')']);
referenceFile = fullfile(metadataDirectory, 'metadata_reference_fixture.m');
filewrite(referenceFile, [ ...
  "function z = metadata_reference_fixture(x, y)"; ...
  "arguments"; ...
  "  x"; ...
  "  y = x + 1"; ...
  "end"; ...
  "z = y;"; ...
  "end"]);
rehash();
referenceMetadata = metafunction('metadata_reference_fixture');
assert_isequal(referenceMetadata.Signature.Inputs(2).DefaultValue.ReferencedArguments.Name, 'x');
assert_isequal(evaluate(referenceMetadata.Signature.Inputs(2).DefaultValue, 4), 5);
assert_checkerror('evaluate(referenceMetadata.Signature.Inputs(2).DefaultValue)', ...
  'One value is required for each referenced argument.');
collisionFile = fullfile(metadataDirectory, 'metadata_expression_fixture.m');
filewrite(collisionFile, [ ...
  "function z = metadata_expression_fixture(expression, x, z)"; ...
  "arguments"; ...
  "  expression"; ...
  "  x"; ...
  "  z = expression' + x"; ...
  "end"; ...
  "end"]);
rehash();
collisionMetadata = metafunction('metadata_expression_fixture');
collisionDefault = collisionMetadata.Signature.Inputs(3).DefaultValue;
assert_isequal({collisionDefault.ReferencedArguments.Name}, {'expression', 'x'});
assert_isequal(evaluate(collisionDefault, 2, 3), 5);
validatorFile = fullfile(metadataDirectory, 'metadata_local_validator_fixture.m');
filewrite(validatorFile, [ ...
  "function y = metadata_local_validator_fixture(x)"; ...
  "arguments"; ...
  "  x {metadata_must_be_positive}"; ...
  "end"; ...
  "y = x;"; ...
  "end"; ...
  "function metadata_must_be_positive(x)"; ...
  "if x <= 0"; ...
  "  error('Value must be positive.');"; ...
  "end"; ...
  "end"]);
rehash();
validatorMetadata = metafunction('metadata_local_validator_fixture');
validatorHandle = validatorMetadata.Signature.Inputs.Validation.Functions.Function;
feval(validatorHandle, 3);
assert_checkerror('feval(validatorHandle, 0)', 'Value must be positive.');
classValidationFile = fullfile(metadataDirectory, 'metadata_class_validation_fixture.m');
filewrite(classValidationFile, [ ...
  "function y = metadata_class_validation_fixture(x)"; ...
  "arguments"; ...
  "  x ClassdefOverloadDispatch"; ...
  "end"; ...
  "y = x;"; ...
  "end"]);
rehash();
addpath([modulepath('interpreter', 'tests'), '/classdef']);
classValidation = metafunction('metadata_class_validation_fixture');
classMetadata = classValidation.Signature.Inputs.Validation.Class;
assert_isequal(classMetadata.Name, 'ClassdefOverloadDispatch');
assert_istrue(any(strcmp({classMetadata.MethodList.Name}, 'isnan')));
rmpath([modulepath('interpreter', 'tests'), '/classdef']);
rmpath(metadataDirectory);
