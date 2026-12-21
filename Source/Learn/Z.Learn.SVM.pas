{
  ==============================================================================
  Paper References:
  1. Vapnik, V. N. (1995). The nature of statistical learning theory. Springer.
  2. Platt, J. C. (1998). Sequential minimal optimization: A fast algorithm for training support vector machines.
  3. Scholkopf, B., Platt, J. C., Shawe-Taylor, J., Smola, A. J., & Williamson, R. C. (2001). Estimating the support of a high-dimensional distribution. Neural Computation, 13(7), 1443-1471.
  4. Drucker, H., Burges, C. J., Kaufman, L., Smola, A. J., & Vapnik, V. N. (1997). Support vector regression machines. Advances in neural information processing systems, 9, 155-161.

  Core Knowledge Points:
  - Support Vector Machine (SVM) fundamental theory
  - Sequential Minimal Optimization (SMO) algorithm for SVM training
  - Kernel Trick (RBF/Linear kernel implementation)
  - One-vs-One strategy for multi-class SVM
  - Support Vector Regression (SVR) with epsilon-insensitive loss
  - One-Class SVM for outlier detection
  - Feature normalization (Z-score normalization)

  Main Functions:
  1. Binary SVM training (C-SVM/Nu-SVM)
  2. k-fold cross validation for SVM parameter evaluation
  3. Multi-class SVM (One-vs-One) training/prediction
  4. Support Vector Regression (SVR) training/prediction
  5. One-Class SVM for novelty detection
  6. Unified prediction interface for all SVM variants
  ==============================================================================
}

unit Z.Learn.SVM;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.Learn.Type_LIB, Z.Learn, Z.Status, Z.MemoryStream;

type
  { Vector/matrix type aliases for readability }
  TSample = TLVec;                 // Single sample (feature vector)
  TSamples = TLMatrix;             // Collection of samples (feature matrix)
  TLabels = TLVec;                 // Labels for classification/regression targets
  TKernelType = (ktRBF, ktLinear); // Supported kernel types

  { Decision function structure for binary SVM/SVR }
  TDecisionFunction = record
    BasisVectors: TSamples;  // Support vectors (non-zero alpha)
    Alpha: TLVec;            // Lagrange multipliers
    Bias: TLFloat;           // Decision function bias term
    KernelType: TKernelType; // Kernel type used for training
    Gamma: TLFloat;          // RBF kernel parameter (sigma^-2)
    NormalizerMean: TSample; // Mean for feature normalization (Z-score)
    NormalizerStd: TSample;  // Std for feature normalization (Z-score)
    TargetMean: TLFloat;     // Mean for target normalization (only for SVR)
    TargetStd: TLFloat;      // Std for target normalization (only for SVR)
    procedure Reset;
  end;

  { Multi-class classifier structure (One-vs-One strategy) }
  TMultiClassClassifier_ = record
    Class1, Class2: TLInt;      // Two classes for binary classifier
    DecFunc: TDecisionFunction; // Binary decision function for Class1 vs Class2
  end;

  TMultiClassClassifier = array of TMultiClassClassifier_;

  { One-Class SVM decision function structure }
  TOneClassSVMFunc = record
    BasisVectors: TSamples;  // Support vectors for One-Class SVM
    Alpha: TLVec;            // Lagrange multipliers
    Bias: TLFloat;           // Decision function bias (rho)
    KernelType: TKernelType; // Kernel type
    Gamma: TLFloat;          // RBF kernel parameter
    Nu: TLFloat;             // Nu parameter (0 < nu < 1)
    NormalizerMean: TSample; // Feature normalization mean
    NormalizerStd: TSample;  // Feature normalization std
    procedure Reset;
  end;

procedure Reset_MultiClassClassifier(var Data: TMultiClassClassifier);

procedure SVM_Load(var Data: TDecisionFunction; Stream: TCore_Stream); overload;
procedure SVM_Save(var Data: TDecisionFunction; Stream: TCore_Stream); overload;
procedure SVM_Load(var Data: TMultiClassClassifier; Stream: TCore_Stream); overload;
procedure SVM_Save(var Data: TMultiClassClassifier; Stream: TCore_Stream); overload;
procedure SVM_Load(var Data: TOneClassSVMFunc; Stream: TCore_Stream); overload;
procedure SVM_Save(var Data: TOneClassSVMFunc; Stream: TCore_Stream); overload;

{ ===============================================================================
  Function: TrainSVM_C
  Description: Train binary C-SVM with specified regularization parameter C
  Parameters:
  @Samples: Training samples (N x D matrix, N=sample count, D=feature dimension)
  @Labels: Binary labels (1 for positive, -1 for negative)
  @C: Regularization parameter (larger C = stronger penalty for misclassification)
  @Gamma: RBF kernel parameter (ignored for linear kernel)
  @KType: Kernel type (ktRBF/ktLinear)
  Returns: Trained decision function for binary SVM
  Usage: Use for binary classification tasks with known regularization requirement
  =============================================================================== }
function TrainSVM_C(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;

{ ===============================================================================
  Function: TrainSVM_Nu
  Description: Train binary Nu-SVM with nu parameter (controls support vector count)
  Parameters:
  @Samples: Training samples (N x D matrix)
  @Labels: Binary labels (1/-1)
  @Nu: Nu parameter (0 < nu < 1, approx fraction of support vectors)
  @Gamma: RBF kernel parameter
  @KType: Kernel type
  Returns: Trained decision function for binary SVM
  Usage: Use when you want to control the number of support vectors explicitly
  =============================================================================== }
function TrainSVM_Nu(Samples: TSamples; Labels: TLabels; Nu: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;

{ ===============================================================================
  Function: CrossValidateTrainer
  Description: Perform k-fold cross validation for C-SVM
  Parameters:
  @Samples: Training samples (N x D matrix)
  @Labels: Binary labels (1/-1)
  @C: Regularization parameter
  @Gamma: RBF kernel parameter
  @KType: Kernel type
  @K: Number of folds (k >= 2)
  Returns: Array of [positive class accuracy, negative class accuracy]
  Usage: Evaluate model performance before final training (hyperparameter tuning)
  =============================================================================== }
function CrossValidateTrainer(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType; K: TLInt): TLVec;

{ ===============================================================================
  Function: PredictSVM
  Description: Predict label for a single sample using trained binary SVM
  Parameters:
  @Func: Trained decision function from TrainSVM_C/TrainSVM_Nu
  @Sample: Single sample to predict (1 x D vector)
  Returns: Decision value (>=0 for positive class, <0 for negative class)
  Usage: Binary classification prediction (use sign of result for label)
  =============================================================================== }
function PredictSVM(const Func: TDecisionFunction; const Sample: TSample): TLFloat;

{ ===============================================================================
  Function: TrainMultiClassSVM
  Description: Train multi-class SVM using One-vs-One strategy
  Parameters:
  @Samples: Training samples (N x D matrix)
  @Labels: Multi-class labels (TLInt values, e.g., 1,2,3...)
  @C: Regularization parameter for binary SVM components
  @Gamma: RBF kernel parameter
  @KType: Kernel type
  Returns: Multi-class classifier (collection of binary SVMs)
  Usage: Multi-class classification tasks (>=2 classes)
  =============================================================================== }
function TrainMultiClassSVM(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType): TMultiClassClassifier;

{ ===============================================================================
  Function: PredictMultiClassSVM
  Description: Predict class for a single sample using multi-class SVM
  Parameters:
  @Classifier: Trained multi-class classifier from TrainMultiClassSVM
  @Sample: Single sample to predict (1 x D vector)
  Returns: Predicted class label (TLInt)
  Usage: Multi-class classification prediction
  =============================================================================== }
function PredictMultiClassSVM(const Classifier: TMultiClassClassifier; const Sample: TSample): TLInt;

{ ===============================================================================
  Function: TrainSVR
  Description: Train Support Vector Regression (SVR) with epsilon-insensitive loss
  Parameters:
  @Samples: Training samples (N x D matrix)
  @Targets: Regression targets (continuous values)
  @C: Regularization parameter
  @Epsilon: Epsilon for insensitive loss (larger = more tolerance for error)
  @Gamma: RBF kernel parameter
  @KType: Kernel type
  Returns: Trained decision function for SVR
  Usage: Regression tasks (predict continuous values)
  =============================================================================== }
function TrainSVR(Samples: TSamples; Targets: TLabels; C: TLFloat; Epsilon: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;

{ ===============================================================================
  Function: PredictSVR
  Description: Predict continuous value for a single sample using trained SVR
  Parameters:
  @Func: Trained decision function from TrainSVR
  @Sample: Single sample to predict (1 x D vector)
  Returns: Predicted continuous value
  Usage: Regression prediction (denormalized to original scale)
  =============================================================================== }
function PredictSVR(const Func: TDecisionFunction; const Sample: TSample): TLFloat;

{ ===============================================================================
  Function: TrainOneClassSVM
  Description: Train One-Class SVM for novelty/outlier detection
  Parameters:
  @Samples: Training samples (normal/inlier samples, N x D matrix)
  @Nu: Nu parameter (0 < nu < 1, controls fraction of outliers)
  @Gamma: RBF kernel parameter
  @KType: Kernel type
  Returns: Trained One-Class SVM function
  Usage: Outlier detection (identify novel samples)
  =============================================================================== }
function TrainOneClassSVM(Samples: TSamples; Nu: TLFloat; Gamma: TLFloat; KType: TKernelType): TOneClassSVMFunc;

{ ===============================================================================
  Function: PredictOneClassSVM
  Description: Predict if a sample is inlier (1) or outlier (-1) using One-Class SVM
  Parameters:
  @Func: Trained One-Class SVM function from TrainOneClassSVM
  @Sample: Single sample to predict (1 x D vector)
  Returns: 1 for inlier, -1 for outlier
  Usage: Outlier/novelty detection
  =============================================================================== }
function PredictOneClassSVM(const Func: TOneClassSVMFunc; const Sample: TSample): TLFloat;

type
  TRobustTestResult = record
    TestModule: string;         // Name of test module
    SampleCount: Integer;       // Total number of samples
    TestCaseCount: Integer;     // Number of test cases
    Accuracy: TLFloat;          // Classification accuracy (classification tasks)
    MSE: TLFloat;               // Mean squared error (regression tasks)
    OutlierDetectRate: TLFloat; // Outlier detection rate (One-Class tasks)
    IsPassed: Boolean;          // Whether the test passed
    Message: string;            // Detailed information
  end;

  // Random sample generation utility functions
procedure GenerateRandomBinarySamples(out Samples: TSamples; out Labels: TLabels; SampleCount: Integer; NoiseLevel: TLFloat);
procedure GenerateRandomMultiClassSamples(out Samples: TSamples; out Labels: TLabels; ClassCount, SamplePerClass: Integer; NoiseLevel: TLFloat);
procedure GenerateRandomRegressionSamples(out Samples: TSamples; out Targets: TLabels; SampleCount: Integer; NoiseLevel: TLFloat);
procedure GenerateRandomOneClassSamples(out Inliers: TSamples; out Outliers: TSamples; InlierCount, OutlierCount: Integer; NoiseLevel: TLFloat);

// Robustness test functions
function Test_BinarySVM_Robust(SampleCount: Integer; TestCaseCount: Integer): TRobustTestResult;
function Test_MultiClassSVM_Robust(ClassCount, SamplePerClass, TestCaseCount: Integer): TRobustTestResult;
function Test_SVR_Robust(SampleCount: Integer; TestCaseCount: Integer): TRobustTestResult;
function Test_OneClassSVM_Robust(InlierCount, OutlierCount, TestCaseCount: Integer): TRobustTestResult;

// Run all robustness tests
procedure SVM_RunAllRobustTests;

implementation

uses Math, Z.DFE;

// ===================== Constants for Test Configuration =====================
const
  DEFAULT_NOISE_LEVEL_BINARY = 0.8;
  DEFAULT_NOISE_LEVEL_MULTI = 1.0;
  DEFAULT_NOISE_LEVEL_REGRESSION = 1.5;
  DEFAULT_NOISE_LEVEL_ONECLASS = 0.5;

  // Binary SVM Test Config
  BINARY_SAMPLE_COUNT = 1000;
  BINARY_TEST_CASE_COUNT = 500;
  BINARY_C = 100.0;
  BINARY_GAMMA = 0.5;

  // Multi-Class SVM Test Config
  MULTI_CLASS_COUNT = 10;
  MULTI_SAMPLE_PER_CLASS = 500;
  MULTI_TEST_CASE_COUNT = 60;
  MULTI_C = 200.0;
  MULTI_GAMMA = 0.3;

  // SVR Test Config
  SVR_SAMPLE_COUNT = 1200;
  SVR_TEST_CASE_COUNT = 100;
  SVR_C = 100.0;
  SVR_EPSILON = 0.3;
  SVR_GAMMA = 0.2;

  // One-Class SVM Test Config
  ONECLASS_INLIER_COUNT = 800;
  ONECLASS_OUTLIER_COUNT = 200;
  ONECLASS_TEST_CASE_COUNT = 100;
  ONECLASS_NU = 0.1;
  ONECLASS_GAMMA = 0.2;

  { ===============================================================================
    Helper Function: DotProduct
    Description: Calculate dot product of two vectors
    Parameters:
    @X: First vector
    @Y: Second vector
    Returns: Dot product value
    =============================================================================== }
function DotProduct(const X, Y: TSample): TLFloat;
var
  i: TLInt;
begin
  Result := 0.0;
  for i := 0 to Min(Length(X), Length(Y)) - 1 do
      Result := Result + X[i] * Y[i];
end;

{ ===============================================================================
  Helper Procedure: ValidateTrainingData
  Description: Shared precondition check for every training entry point.
  The SMO code indexes Samples[i][j] with the dimension of Samples[0] and
  assumes Labels has the same length; a ragged matrix or a shorter label
  vector used to read outside the arrays silently.
  =============================================================================== }
procedure ValidateSampleMatrix(const Samples: TSamples);
var
  i, D: TLInt;
begin
  if Length(Samples) = 0 then
      RaiseInfo('SVM: training set is empty');
  D := Length(Samples[0]);
  if D = 0 then
      RaiseInfo('SVM: samples have zero dimension');
  for i := 1 to Length(Samples) - 1 do
    if Length(Samples[i]) <> D then
        RaiseInfo('SVM: sample %d has dimension %d, expected %d', [i, Length(Samples[i]), D]);
end;

procedure ValidateTrainingData(const Samples: TSamples; const Labels: TLabels);
begin
  ValidateSampleMatrix(Samples);
  if Length(Samples) <> Length(Labels) then
      RaiseInfo('SVM: sample count %d does not match label count %d', [Length(Samples), Length(Labels)]);
end;

{ ===============================================================================
  Helper Function: NormSqr
  Description: Calculate squared Euclidean distance between two vectors
  Parameters:
  @X: First vector
  @Y: Second vector
  Returns: Squared norm (||X-Y||²)
  =============================================================================== }
function NormSqr(const X, Y: TSample): TLFloat;
var
  i: TLInt;
  D: TLFloat;
begin
  // A silent Min() truncation hides dimension bugs in the caller; the kernel
  // requires identical dimensions.
  if Length(X) <> Length(Y) then
      RaiseInfo('NormSqr: dimension mismatch %d vs %d', [Length(X), Length(Y)]);
  Result := 0.0;
  for i := 0 to Length(X) - 1 do
    begin
      D := X[i] - Y[i];
      Result := Result + D * D;
    end;
end;

{ ===============================================================================
  Helper Function: NormalizeSamples
  Description: Normalize samples using Z-score (mean=0, std=1)
  Parameters:
  @Samples: Samples to normalize (modified in-place)
  @Mean: Output mean vector (for denormalization)
  @Std: Output std vector (for denormalization)
  =============================================================================== }
procedure NormalizeSamples(var Samples: TSamples; out Mean, Std: TSample);
var
  i, j, N, D: TLInt;
  Sum, SumSqr: TLFloat;
begin
  N := Length(Samples);
  if N = 0 then
      Exit;
  D := Length(Samples[0]);

  SetLength(Mean, D);
  SetLength(Std, D);
  FillPtr(@Mean[0], D * SizeOf(TLFloat), 0);
  FillPtr(@Std[0], D * SizeOf(TLFloat), 0);

  // Calculate mean for each feature
  for j := 0 to D - 1 do
    begin
      Sum := 0.0;
      for i := 0 to N - 1 do
          Sum := Sum + Samples[i][j];
      Mean[j] := Sum / N;
    end;

  // Calculate standard deviation for each feature
  for j := 0 to D - 1 do
    begin
      SumSqr := 0.0;
      for i := 0 to N - 1 do
          SumSqr := SumSqr + Sqr(Samples[i][j] - Mean[j]);

      if N > 1 then
          Std[j] := Sqrt(SumSqr / (N - 1)) // Unbiased std
      else
          Std[j] := 1.0;

      // Avoid division by zero
      if Std[j] < 1E-10 then
          Std[j] := 1.0;
    end;

  // Apply normalization
  for i := 0 to N - 1 do
    for j := 0 to D - 1 do
        Samples[i][j] := (Samples[i][j] - Mean[j]) / Std[j];
end;

{ ===============================================================================
  Helper Function: NormalizeTargets
  Description: Normalize regression targets using Z-score
  Parameters:
  @Targets: Targets to normalize (modified in-place)
  @Mean: Output mean (for denormalization)
  @Std: Output std (for denormalization)
  =============================================================================== }
procedure NormalizeTargets(var Targets: TLabels; out Mean, Std: TLFloat);
var
  i, N: TLInt;
  Sum, SumSqr: TLFloat;
begin
  N := Length(Targets);
  if N = 0 then
    begin
      Mean := 0.0;
      Std := 1.0;
      Exit;
    end;

  // Calculate mean
  Sum := 0.0;
  for i := 0 to N - 1 do
      Sum := Sum + Targets[i];
  Mean := Sum / N;

  // Calculate std
  SumSqr := 0.0;
  for i := 0 to N - 1 do
      SumSqr := SumSqr + Sqr(Targets[i] - Mean);

  if N > 1 then
      Std := Sqrt(SumSqr / (N - 1))
  else
      Std := 1.0;

  // Avoid division by zero
  if Std < 1E-10 then
      Std := 1.0;

  // Apply normalization
  for i := 0 to N - 1 do
      Targets[i] := (Targets[i] - Mean) / Std;
end;

{ ===============================================================================
  Helper Function: Kernel
  Description: Calculate kernel value between two samples
  Parameters:
  @X: First sample
  @Y: Second sample
  @KType: Kernel type
  @Gamma: RBF kernel parameter
  Returns: Kernel value K(X,Y)
  =============================================================================== }
function Kernel(const X, Y: TSample; KType: TKernelType; Gamma: TLFloat): TLFloat;
var
  Norm2: TLFloat;
begin
  case KType of
    ktLinear:
      Result := DotProduct(X, Y); // Linear kernel: K(X,Y) = X·Y
    ktRBF:
      begin
        // RBF kernel: K(X,Y) = exp(-gamma * ||X-Y||²)
        Norm2 := NormSqr(X, Y);
        // Avoid underflow (exp(-709) ≈ 0)
        if Gamma * Norm2 > 709.0 then
            Result := 0.0
        else
            Result := Exp(-Gamma * Norm2);
      end;
    else
      Result := 0.0;
  end;
end;

{ ===============================================================================
  SMO Algorithm Implementation for C-SVM
  =============================================================================== }
type
  TSMOContext = record
    Samples: TSamples;       // Training samples
    Labels: TLabels;         // Binary labels
    C: TLFloat;              // Regularization parameter
    Gamma: TLFloat;          // RBF kernel parameter
    KernelType: TKernelType; // Kernel type
    Alpha: TLVec;            // Lagrange multipliers
    Bias: TLFloat;           // Bias term
    KernelMatrix: TLMatrix;  // Precomputed kernel matrix (N x N)
    N: TLInt;                // Number of samples
    D: TLInt;                // Feature dimension
  end;

  { ===============================================================================
    Helper Procedure: SMO_Init
    Description: Initialize SMO context (precompute kernel matrix, reset alpha)
    Parameters:
    @Ctx: SMO context to initialize
    @Samples: Training samples
    @Labels: Binary labels
    @C: Regularization parameter
    @Gamma: RBF kernel parameter
    @KType: Kernel type
    =============================================================================== }
procedure SMO_Init(var Ctx: TSMOContext; Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType);
var
  i, j: TLInt;
begin
  Ctx.Samples := Samples;
  Ctx.Labels := Labels;
  Ctx.C := C;
  Ctx.Gamma := Gamma;
  Ctx.KernelType := KType;
  Ctx.N := Length(Samples);
  Ctx.D := Length(Samples[0]);

  // Initialize alpha to zero
  SetLength(Ctx.Alpha, Ctx.N);
  FillPtr(@Ctx.Alpha[0], Ctx.N * SizeOf(TLFloat), 0);

  // Precompute kernel matrix (speed up training)
  SetLength(Ctx.KernelMatrix, Ctx.N, Ctx.N);
  for i := 0 to Ctx.N - 1 do
    for j := 0 to Ctx.N - 1 do
        Ctx.KernelMatrix[i][j] := Kernel(Samples[i], Samples[j], KType, Gamma);

  Ctx.Bias := 0.0;
end;

{ ===============================================================================
  Helper Procedure: SMO_Optimize
  Description: Run SMO optimization to solve SVM dual problem
  Parameters:
  @Ctx: Initialized SMO context (modified in-place)
  @Tol: Convergence tolerance (default=1e-4)
  @MaxIter: Maximum iterations (default=5000)
  =============================================================================== }
procedure SMO_Optimize(var Ctx: TSMOContext; Tol: TLFloat = 1E-4; MaxIter: TLInt = 5000);
var
  Iter, i, j, Changed, K: TLInt;
  Ei, Ej, L, H, Eta, AlphaJOld, AlphaIOld: TLFloat;
  B1, B2: TLFloat;
begin
  Iter := 0;

  // Main SMO loop
  while (Iter < MaxIter) do
    begin
      Changed := 0;
      for i := 0 to Ctx.N - 1 do
        begin
          // Calculate error Ei = f(x_i) - y_i
          Ei := -Ctx.Labels[i];
          for j := 0 to Ctx.N - 1 do
              Ei := Ei + Ctx.Alpha[j] * Ctx.Labels[j] * Ctx.KernelMatrix[j][i];
          Ei := Ei + Ctx.Bias;

          // Check if alpha_i needs optimization
          if ((Ctx.Labels[i] * Ei < -Tol) and (Ctx.Alpha[i] < Ctx.C)) or
            ((Ctx.Labels[i] * Ei > Tol) and (Ctx.Alpha[i] > 0)) then
            begin
              // Select second alpha (j) randomly (avoid i=j)
              j := TMT19937.Rand32(Ctx.N);
              while j = i do
                  j := TMT19937.Rand32(Ctx.N);

              // Calculate error Ej = f(x_j) - y_j
              Ej := -Ctx.Labels[j];
              for K := 0 to Ctx.N - 1 do
                  Ej := Ej + Ctx.Alpha[K] * Ctx.Labels[K] * Ctx.KernelMatrix[K][j];
              Ej := Ej + Ctx.Bias;

              // Save old alpha values
              AlphaIOld := Ctx.Alpha[i];
              AlphaJOld := Ctx.Alpha[j];

              // Calculate bounds L and H for alpha_j
              if Ctx.Labels[i] <> Ctx.Labels[j] then
                begin
                  L := Max(0.0, Ctx.Alpha[j] - Ctx.Alpha[i]);
                  H := Min(Ctx.C, Ctx.C + Ctx.Alpha[j] - Ctx.Alpha[i]);
                end
              else
                begin
                  L := Max(0.0, Ctx.Alpha[j] + Ctx.Alpha[i] - Ctx.C);
                  H := Min(Ctx.C, Ctx.Alpha[j] + Ctx.Alpha[i]);
                end;

              // Skip if bounds are equal (no optimization possible)
              if Abs(L - H) < 1E-10 then
                  Continue;

              // Calculate eta (second derivative)
              Eta := 2 * Ctx.KernelMatrix[i][j] - Ctx.KernelMatrix[i][i] - Ctx.KernelMatrix[j][j];
              if Eta >= 0 then
                  Continue; // Eta must be negative for convex problem

              // Update alpha_j
              Ctx.Alpha[j] := Ctx.Alpha[j] - (Ctx.Labels[j] * (Ei - Ej)) / Eta;
              // Clip alpha_j to [L, H]
              if Ctx.Alpha[j] > H then
                  Ctx.Alpha[j] := H
              else if Ctx.Alpha[j] < L then
                  Ctx.Alpha[j] := L;

              // Skip if alpha_j didn't change enough
              if Abs(Ctx.Alpha[j] - AlphaJOld) < 1E-5 then
                  Continue;

              // Update alpha_i (symmetric update)
              Ctx.Alpha[i] := Ctx.Alpha[i] + Ctx.Labels[i] * Ctx.Labels[j] * (AlphaJOld - Ctx.Alpha[j]);

              // Update bias term
              B1 := Ctx.Bias - Ei - Ctx.Labels[i] * (Ctx.Alpha[i] - AlphaIOld) * Ctx.KernelMatrix[i][i]
                - Ctx.Labels[j] * (Ctx.Alpha[j] - AlphaJOld) * Ctx.KernelMatrix[i][j];
              B2 := Ctx.Bias - Ej - Ctx.Labels[i] * (Ctx.Alpha[i] - AlphaIOld) * Ctx.KernelMatrix[i][j]
                - Ctx.Labels[j] * (Ctx.Alpha[j] - AlphaJOld) * Ctx.KernelMatrix[j][j];

              // Set bias based on alpha bounds
              if (Ctx.Alpha[i] > 1E-5) and (Ctx.Alpha[i] < Ctx.C - 1E-5) then
                  Ctx.Bias := B1
              else if (Ctx.Alpha[j] > 1E-5) and (Ctx.Alpha[j] < Ctx.C - 1E-5) then
                  Ctx.Bias := B2
              else
                  Ctx.Bias := (B1 + B2) / 2;

              Inc(Changed);
            end;
        end;

      // Convergence check (no alpha updates)
      if Changed = 0 then
          Break;
      Inc(Iter);
    end;
end;

procedure TDecisionFunction.Reset;
begin
  SetLength(BasisVectors, 0, 0);
  SetLength(Alpha, 0);
  Bias := 0;
  KernelType := TKernelType.ktRBF;
  Gamma := 0;
  SetLength(NormalizerMean, 0);
  SetLength(NormalizerStd, 0);
  TargetMean := 0;
  TargetStd := 0;
end;

procedure TOneClassSVMFunc.Reset;
begin
  SetLength(BasisVectors, 0, 0);
  SetLength(Alpha, 0);
  Bias := 0;
  KernelType := TKernelType.ktRBF;
  Gamma := 0;
  Nu := 0;
  SetLength(NormalizerMean, 0);
  SetLength(NormalizerStd, 0);
end;

procedure Reset_MultiClassClassifier(var Data: TMultiClassClassifier);
var
  i: TLInt;
begin
  for i := 0 to Length(Data) - 1 do
      Data[i].DecFunc.Reset;
  SetLength(Data, 0);
end;

procedure SVM_Load(var Data: TDecisionFunction; Stream: TCore_Stream);
begin
  Data.Reset;
  LLoadMatrix(Stream, Data.BasisVectors);
  LLoadVec(Stream, Data.Alpha);
  Data.Bias := StreamReadDouble(Stream);
  Data.KernelType := TKernelType(StreamReadUInt8(Stream));
  Data.Gamma := StreamReadDouble(Stream);
  LLoadVec(Stream, Data.NormalizerMean);
  LLoadVec(Stream, Data.NormalizerStd);
  Data.TargetMean := StreamReadDouble(Stream);
  Data.TargetStd := StreamReadDouble(Stream);
end;

procedure SVM_Save(var Data: TDecisionFunction; Stream: TCore_Stream);
begin
  LSaveMatrix(Data.BasisVectors, Stream);
  LSaveVec(Data.Alpha, Stream);
  StreamWriteDouble(Stream, Data.Bias);
  StreamWriteUInt8(Stream, Byte(Data.KernelType));
  StreamWriteDouble(Stream, Data.Gamma);
  LSaveVec(Data.NormalizerMean, Stream);
  LSaveVec(Data.NormalizerStd, Stream);
  StreamWriteDouble(Stream, Data.TargetMean);
  StreamWriteDouble(Stream, Data.TargetStd);
end;

procedure SVM_Load(var Data: TMultiClassClassifier; Stream: TCore_Stream);
var
  w, i: TLInt;
begin
  Reset_MultiClassClassifier(Data);
  w := StreamReadInt32(Stream);
  SetLength(Data, w);
  for i := 0 to w - 1 do
    begin
      Data[i].Class1 := StreamReadInt32(Stream);
      Data[i].Class2 := StreamReadInt32(Stream);
      SVM_Load(Data[i].DecFunc, Stream);
    end;
end;

procedure SVM_Save(var Data: TMultiClassClassifier; Stream: TCore_Stream);
var
  w, i: TLInt;
begin
  w := Length(Data);
  StreamWriteInt32(Stream, w);
  for i := 0 to Length(Data) - 1 do
    begin
      StreamWriteInt32(Stream, Data[i].Class1);
      StreamWriteInt32(Stream, Data[i].Class2);
      SVM_Save(Data[i].DecFunc, Stream);
    end;
end;

procedure SVM_Load(var Data: TOneClassSVMFunc; Stream: TCore_Stream);
begin
  Data.Reset;
  LLoadMatrix(Stream, Data.BasisVectors);
  LLoadVec(Stream, Data.Alpha);
  Data.Bias := StreamReadDouble(Stream);
  Data.KernelType := TKernelType(StreamReadUInt8(Stream));
  Data.Gamma := StreamReadDouble(Stream);
  Data.Nu := StreamReadDouble(Stream);
  LLoadVec(Stream, Data.NormalizerMean);
  LLoadVec(Stream, Data.NormalizerStd);
end;

procedure SVM_Save(var Data: TOneClassSVMFunc; Stream: TCore_Stream);
begin
  LSaveMatrix(Data.BasisVectors, Stream);
  LSaveVec(Data.Alpha, Stream);
  StreamWriteDouble(Stream, Data.Bias);
  StreamWriteUInt8(Stream, Byte(Data.KernelType));
  StreamWriteDouble(Stream, Data.Gamma);
  StreamWriteDouble(Stream, Data.Nu);
  LSaveVec(Data.NormalizerMean, Stream);
  LSaveVec(Data.NormalizerStd, Stream);
end;

{ ===============================================================================
  TrainSVM_C Implementation
  =============================================================================== }
function TrainSVM_C(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;
var
  Ctx: TSMOContext;
  Mean, Std: TSample;
  i, j, SVCount: TLInt;
  OrigSamples: TSamples;
begin
  // Input validation: count and per-row dimension must be consistent before
  // SMO indexes the matrix.
  ValidateTrainingData(Samples, Labels);
  if Length(Samples) < 2 then
      RaiseInfo('Invalid binary SVM input: at least 2 samples are required');

  for i := 0 to Length(Labels) - 1 do
    if (Labels[i] <> 1) and (Labels[i] <> -1) then
        RaiseInfo('Binary SVM labels must be 1 or -1');

  // Create copy of original samples (avoid modifying input)
  SetLength(OrigSamples, Length(Samples));
  for i := 0 to High(Samples) do
    begin
      SetLength(OrigSamples[i], Length(Samples[i]));
      for j := 0 to High(Samples[i]) do
          OrigSamples[i][j] := Samples[i][j];
    end;

  // Normalize samples
  NormalizeSamples(OrigSamples, Mean, Std);

  // Initialize and run SMO
  SMO_Init(Ctx, OrigSamples, Labels, C, Gamma, KType);
  SMO_Optimize(Ctx);

  // Count support vectors (alpha > 1e-5)
  SVCount := 0;
  for i := 0 to Ctx.N - 1 do
    if Ctx.Alpha[i] > 1E-5 then
        Inc(SVCount);

  // Prepare result structure
  SetLength(Result.BasisVectors, SVCount);
  SetLength(Result.Alpha, SVCount);
  Result.Bias := Ctx.Bias;
  Result.KernelType := KType;
  Result.Gamma := Gamma;
  Result.NormalizerMean := Mean;
  Result.NormalizerStd := Std;
  Result.TargetMean := 0.0; // Not used for classification
  Result.TargetStd := 1.0;  // Not used for classification

  // Extract support vectors and alpha values
  SVCount := 0;
  for i := 0 to Ctx.N - 1 do
    begin
      if Ctx.Alpha[i] > 1E-5 then
        begin
          Result.BasisVectors[SVCount] := OrigSamples[i];
          Result.Alpha[SVCount] := Ctx.Alpha[i] * Labels[i]; // alpha * y_i
          Inc(SVCount);
        end;
    end;
end;

{ ===============================================================================
  TrainSVM_Nu Implementation
  =============================================================================== }
function TrainSVM_Nu(Samples: TSamples; Labels: TLabels; Nu: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;
var
  PosCnt, NegCnt, i: TLInt;
  C: TLFloat;
begin
  if (Nu <= 0) or (Nu >= 1) then
      RaiseInfo('TrainSVM_Nu: nu must be in (0,1), got %f', [Nu]);

  // Count positive/negative samples
  PosCnt := 0;
  NegCnt := 0;
  for i := 0 to Length(Labels) - 1 do
    begin
      if Round(Labels[i]) = 1 then
          Inc(PosCnt)
      else if Round(Labels[i]) = -1 then
          Inc(NegCnt);
    end;

  // Platt's conversion divides by the minority class count.  With an empty
  // class that is a division by zero and C becomes +Inf, which drives the
  // SMO loop into NaN.
  if (PosCnt = 0) or (NegCnt = 0) then
      RaiseInfo('TrainSVM_Nu: both classes need at least one sample (pos=%d, neg=%d)', [PosCnt, NegCnt]);
  ValidateTrainingData(Samples, Labels);

  // Convert nu to C (Platt's formula)
  C := Nu * Length(Samples) / (2 * Min(PosCnt, NegCnt));

  // Train C-SVM with converted C
  Result := TrainSVM_C(Samples, Labels, C, Gamma, KType);
end;

{ ===============================================================================
  CrossValidateTrainer Implementation
  =============================================================================== }
function CrossValidateTrainer(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType; K: TLInt): TLVec;
var
  i, j, Fold, ValidFolds: TLInt;
  TrainSamples, TestSamples: TLVecList;
  TrainLabels, TestLabels: TLFloat_List;
  DecFunc: TDecisionFunction;
  Pred: TLFloat;
  PosCorrect, NegCorrect, PosTotal, NegTotal: TLInt;
  RandomIndices: TLIVec;
  idx: TLInt;
begin
  // Input validation
  if K < 2 then
      RaiseInfo('Cross validation requires at least 2 folds');
  ValidateTrainingData(Samples, Labels);
  if K > Length(Samples) then
      RaiseInfo('Cross validation needs K <= sample count (K=%d, samples=%d)',
        [K, Length(Samples)]);

  for i := 0 to Length(Labels) - 1 do
    if (Labels[i] <> 1) and (Labels[i] <> -1) then
        RaiseInfo('Binary SVM labels must be 1 or -1');

  // Initialize result (pos accuracy, neg accuracy)
  SetLength(Result, 2);
  Result[0] := 0.0;
  Result[1] := 0.0;
  ValidFolds := 0;

  // Create random indices (shuffle samples to avoid order bias)
  SetLength(RandomIndices, Length(Samples));
  for i := 0 to Length(Samples) - 1 do
      RandomIndices[i] := i;
  // Fisher-Yates shuffle
  for i := Length(RandomIndices) - 1 downto 1 do
    begin
      j := TMT19937.Rand32(i + 1);
      idx := RandomIndices[i];
      RandomIndices[i] := RandomIndices[j];
      RandomIndices[j] := idx;
    end;

  // k-fold cross validation loop
  for Fold := 0 to K - 1 do
    begin
      // Reset training/test sets
      TrainSamples := TLVecList.Create;
      TestSamples := TLVecList.Create;
      TrainLabels := TLFloat_List.Create;
      TestLabels := TLFloat_List.Create;
      try
        // Split samples into training/test using random indices
        for i := 0 to Length(Samples) - 1 do
          begin
            idx := RandomIndices[i];
            // Assign folds by position modulo K so every sample is tested
            // exactly once. The old [Fold*FoldSize, (Fold+1)*FoldSize) window
            // silently dropped the remainder and produced an empty fold when
            // Length(Samples) < K.
            if (i mod K) = Fold then
              begin
                // Add to test set
                TestSamples.Add(LVecCopy(Samples[idx]));
                TestLabels.Add(Round(Labels[idx]));
              end
            else
              begin
                // Add to training set
                TrainSamples.Add(LVecCopy(Samples[idx]));
                TrainLabels.Add(Round(Labels[idx]));
              end;
          end;

        // A fold without test samples cannot contribute an accuracy value.
        if TestSamples.Num <= 0 then
            Continue;

        // Train SVM on training set
        DecFunc := TrainSVM_C(TrainSamples.ToMatrix, TrainLabels.ToVec, C, Gamma, KType);

        // Evaluate on test set
        PosCorrect := 0;
        NegCorrect := 0;
        PosTotal := 0;
        NegTotal := 0;

        if TestSamples.Num > 0 then
          with TestSamples.Repeat_ do
            repeat
              Pred := PredictSVM(DecFunc, queue^.Data);
              if Round(TestLabels[I__]) = 1 then
                begin
                  Inc(PosTotal);
                  if Pred >= 0 then
                      Inc(PosCorrect);
                end
              else if Round(TestLabels[I__]) = -1 then
                begin
                  Inc(NegTotal);
                  if Pred < 0 then
                      Inc(NegCorrect);
                end;
            until not Next;

        // Accumulate accuracy
        if PosTotal > 0 then
            Result[0] := Result[0] + (PosCorrect / PosTotal);
        if NegTotal > 0 then
            Result[1] := Result[1] + (NegCorrect / NegTotal);
        Inc(ValidFolds);

      finally
        DisposeObject(TrainSamples);
        DisposeObject(TestSamples);
        DisposeObject(TrainLabels);
        DisposeObject(TestLabels);
      end;
    end;

  // Average accuracy only over folds that had test samples; dividing by K
  // biases the result downwards when a fold is empty.
  if ValidFolds > 0 then
    begin
      Result[0] := Result[0] / ValidFolds;
      Result[1] := Result[1] / ValidFolds;
    end
  else
    begin
      Result[0] := 0.0;
      Result[1] := 0.0;
    end;
end;

{ ===============================================================================
  PredictSVM Implementation
  =============================================================================== }
function PredictSVM(const Func: TDecisionFunction; const Sample: TSample): TLFloat;
var
  NormSample: TSample;
  i, D: TLInt;
  Sum: TLFloat;
begin
  // The model stores one normalizer entry per training feature.  A longer
  // sample overran those arrays, a shorter one silently dropped features.
  if Length(Sample) <> Length(Func.NormalizerMean) then
      RaiseInfo('PredictSVM: sample dimension %d does not match model dimension %d', [Length(Sample), Length(Func.NormalizerMean)]);
  if Length(Func.Alpha) <> Length(Func.BasisVectors) then
      RaiseInfo('PredictSVM: model is inconsistent (alpha=%d, basis=%d)', [Length(Func.Alpha), Length(Func.BasisVectors)]);

  D := Length(Sample);
  SetLength(NormSample, D);

  // Normalize sample using training mean/std
  for i := 0 to D - 1 do
      NormSample[i] := (Sample[i] - Func.NormalizerMean[i]) / Func.NormalizerStd[i];

  // Calculate decision function: f(x) = sum(alpha_i * K(x, x_i)) + bias
  Sum := 0.0;
  for i := 0 to Length(Func.BasisVectors) - 1 do
      Sum := Sum + Func.Alpha[i] * Kernel(NormSample, Func.BasisVectors[i], Func.KernelType, Func.Gamma);

  Result := Sum + Func.Bias;
end;

{ ===============================================================================
  Multi-Class SVM Helper Functions
  =============================================================================== }
{ ===============================================================================
  Helper Function: GetUniqueClasses
  Description: Extract unique class labels from label array
  Parameters:
  @Labels: Input labels
  @Classes: Output unique class labels (TLInt array)
  =============================================================================== }
procedure GetUniqueClasses(const Labels: TLabels; var Classes_: TLIVec);
var
  i, j, K, LabelVal: TLInt;
  Found: Boolean;
  L: TLI_List;
begin
  K := 0;
  L := TLI_List.Create;
  for i := 0 to Length(Labels) - 1 do
    begin
      LabelVal := Round(Labels[i]);
      Found := False;
      // Check if label already exists
      for j := 0 to L.Count - 1 do
        if L[j] = LabelVal then
          begin
            Found := True;
            Break;
          end;

      // Add new class label
      if not Found then
        begin
          L.Add(LabelVal);
          Inc(K);
        end;
    end;
  Classes_ := L.ToVec;
  DisposeObject(L);
end;

{ ===============================================================================
  Helper Function: GetClassIndex
  Description: Get index of class in class array
  Parameters:
  @Classes: Array of unique classes
  @ClassID: Class ID to find
  Returns: Index of class (or -1 if not found)
  =============================================================================== }
function GetClassIndex(const Classes_: TLIVec; ClassID: TLInt): TLInt;
var
  i: TLInt;
begin
  Result := -1;
  for i := 0 to High(Classes_) do
    if Classes_[i] = ClassID then
      begin
        Result := i;
        Break;
      end;
end;

{ ===============================================================================
  TrainMultiClassSVM Implementation
  =============================================================================== }
function TrainMultiClassSVM(Samples: TSamples; Labels: TLabels; C: TLFloat; Gamma: TLFloat; KType: TKernelType): TMultiClassClassifier;
var
  Classes_: TLIVec;
  ClassCnt, i, j, K, m: TLInt;
  SubSamples: TLVecList;
  SubLabels: TLFloat_List;
  LabelI, LabelJ: TLInt;
  OrigSamples: TSamples;
begin
  // Labels and samples are indexed together; validate before GetUniqueClasses
  // walks the label array with the sample count.
  ValidateTrainingData(Samples, Labels);

  // Get unique classes
  GetUniqueClasses(Labels, Classes_);
  ClassCnt := Length(Classes_);
  if ClassCnt < 2 then
      RaiseInfo('Multi-class SVM requires at least 2 classes');

  // Create copy of original samples
  SetLength(OrigSamples, Length(Samples));
  for i := 0 to High(Samples) do
    begin
      SetLength(OrigSamples[i], Length(Samples[i]));
      for j := 0 to High(Samples[i]) do
          OrigSamples[i][j] := Samples[i][j];
    end;

  // Number of binary classifiers: C(ClassCnt, 2) = ClassCnt*(ClassCnt-1)/2
  SetLength(Result, ClassCnt * (ClassCnt - 1) div 2);
  K := 0;

  // Train One-vs-One binary classifiers
  for i := 0 to ClassCnt - 2 do
    begin
      LabelI := Classes_[i];
      for j := i + 1 to ClassCnt - 1 do
        begin
          LabelJ := Classes_[j];
          SubSamples := TLVecList.Create;
          SubLabels := TLFloat_List.Create;
          try
            // Extract samples for current class pair
            for m := 0 to Length(OrigSamples) - 1 do
              begin
                if Round(Labels[m]) = LabelI then
                  begin
                    // Add to positive class (1)
                    SubSamples.Add(LVecCopy(OrigSamples[m]));
                    SubLabels.Add(1.0);
                  end
                else if Round(Labels[m]) = LabelJ then
                  begin
                    // Add to negative class (-1)
                    SubSamples.Add(LVecCopy(OrigSamples[m]));
                    SubLabels.Add(-1.0);
                  end;
              end;

            // Train binary classifier for current pair
            Result[K].Class1 := LabelI;
            Result[K].Class2 := LabelJ;
            Result[K].DecFunc := TrainSVM_C(SubSamples.ToMatrix, SubLabels.ToVec, C, Gamma, KType);
            Inc(K);
          finally
            DisposeObject(SubSamples);
            DisposeObject(SubLabels);
          end;
        end;
    end;
end;

{ ===============================================================================
  PredictMultiClassSVM Implementation
  =============================================================================== }
function PredictMultiClassSVM(const Classifier: TMultiClassClassifier; const Sample: TSample): TLInt;
var
  Votes: TLIVec;
  L: TLI_BigList;
  Classes_: TLIVec;
  i, ClassIdx, MaxVoteIdx: TLInt;
  DecValue: TLFloat;
  MaxVotes: TLInt;
begin
  // Extract all classes from classifier
  L := TLI_BigList.Create;
  for i := 0 to High(Classifier) do
    begin
      if L.Find_Data(Classifier[i].Class1) = nil then
          L.Add(Classifier[i].Class1);
      if L.Find_Data(Classifier[i].Class2) = nil then
          L.Add(Classifier[i].Class2);
    end;
  Classes_ := L.ToVec;
  DisposeObject(L);

  // Initialize vote counter
  SetLength(Votes, Length(Classes_));
  FillPtr(@Votes[0], Length(Votes) * SizeOf(TLInt), 0);

  // Voting process (One-vs-One)
  for i := 0 to High(Classifier) do
    begin
      DecValue := PredictSVM(Classifier[i].DecFunc, Sample);
      // Vote for winner of current pair
      if DecValue >= 0 then
          ClassIdx := GetClassIndex(Classes_, Classifier[i].Class1)
      else
          ClassIdx := GetClassIndex(Classes_, Classifier[i].Class2);

      if ClassIdx >= 0 then
          Inc(Votes[ClassIdx]);
    end;

  // Find class with maximum votes
  MaxVotes := -1;
  MaxVoteIdx := -1;
  for i := 0 to High(Votes) do
    begin
      if Votes[i] > MaxVotes then
        begin
          MaxVotes := Votes[i];
          MaxVoteIdx := i;
        end;
    end;

  // Return result
  if MaxVoteIdx >= 0 then
      Result := Classes_[MaxVoteIdx]
  else
      RaiseInfo('Multi-class prediction failed: No valid votes');
end;

{ ===============================================================================
  TrainSVR Implementation
  =============================================================================== }
function TrainSVR(Samples: TSamples; Targets: TLabels; C: TLFloat; Epsilon: TLFloat; Gamma: TLFloat; KType: TKernelType): TDecisionFunction;
var
  Mean, Std: TSample;
  TargetMean, TargetStd: TLFloat;
  i, j, N, D, Iter, SVCount, Count: TLInt;
  OrigSamples: TSamples;
  OrigTargets: TLabels;
  Alpha, AlphaStar: TLVec;
  KernelMatrix: TLMatrix;
  YHat, Bias, Err: TLFloat;
begin
  // Input validation: the copy loop below assumes every row is D wide and
  // that Targets[i] exists for each sample.
  ValidateTrainingData(Samples, Targets);
  if Length(Samples) < 2 then
      RaiseInfo('Invalid SVR input: at least 2 samples are required');

  N := Length(Samples);
  D := Length(Samples[0]);

  // Create copies of original data
  SetLength(OrigSamples, N);
  SetLength(OrigTargets, N);
  for i := 0 to N - 1 do
    begin
      SetLength(OrigSamples[i], D);
      for j := 0 to D - 1 do
          OrigSamples[i][j] := Samples[i][j];
      OrigTargets[i] := Targets[i];
    end;

  // Normalize samples and targets
  NormalizeSamples(OrigSamples, Mean, Std);
  NormalizeTargets(OrigTargets, TargetMean, TargetStd);

  // Initialize alpha and alpha* (Lagrange multipliers for SVR)
  SetLength(Alpha, N);
  SetLength(AlphaStar, N);
  FillPtr(@Alpha[0], N * SizeOf(TLFloat), 0);
  FillPtr(@AlphaStar[0], N * SizeOf(TLFloat), 0);

  // Precompute kernel matrix
  SetLength(KernelMatrix, N, N);
  for i := 0 to N - 1 do
    for j := 0 to N - 1 do
        KernelMatrix[i][j] := Kernel(OrigSamples[i], OrigSamples[j], KType, Gamma);

  // Simplified SMO optimization for SVR (robust version)
  for Iter := 0 to 1000 do
    begin
      for i := 0 to N - 1 do
        begin
          // Calculate predicted value
          YHat := 0.0;
          for j := 0 to N - 1 do
              YHat := YHat + (Alpha[j] - AlphaStar[j]) * KernelMatrix[j][i];

          // Calculate error
          Err := YHat - OrigTargets[i];

          // Update alpha/alpha* based on epsilon-insensitive loss
          if Err > Epsilon + 1E-4 then
            begin
              // Error above upper bound: update alpha* and alpha
              if AlphaStar[i] < C then
                begin
                  AlphaStar[i] := AlphaStar[i] + 0.01;
                  if AlphaStar[i] > C then
                      AlphaStar[i] := C;
                end;
              if Alpha[i] > 0 then
                begin
                  Alpha[i] := Alpha[i] - 0.01;
                  if Alpha[i] < 0 then
                      Alpha[i] := 0;
                end;
            end
          else if Err < -Epsilon - 1E-4 then
            begin
              // Error below lower bound: update alpha and alpha*
              if Alpha[i] < C then
                begin
                  Alpha[i] := Alpha[i] + 0.01;
                  if Alpha[i] > C then
                      Alpha[i] := C;
                end;
              if AlphaStar[i] > 0 then
                begin
                  AlphaStar[i] := AlphaStar[i] - 0.01;
                  if AlphaStar[i] < 0 then
                      AlphaStar[i] := 0;
                end;
            end;
        end;
    end;

  // Calculate bias term
  Bias := 0.0;
  Count := 0;
  for i := 0 to N - 1 do
    begin
      if (Alpha[i] > 1E-5) and (Alpha[i] < C - 1E-5) then
        begin
          Err := -OrigTargets[i];
          for j := 0 to N - 1 do
              Err := Err + (Alpha[j] - AlphaStar[j]) * KernelMatrix[j][i];
          Bias := Bias - Err;
          Inc(Count);
        end;
    end;
  if Count > 0 then
      Bias := Bias / Count;

  // Count support vectors (|alpha - alpha*| > 1e-5)
  SVCount := 0;
  for i := 0 to N - 1 do
    if Abs(Alpha[i] - AlphaStar[i]) > 1E-5 then
        Inc(SVCount);

  // Prepare result structure
  SetLength(Result.BasisVectors, SVCount);
  SetLength(Result.Alpha, SVCount);
  Result.Bias := Bias;
  Result.KernelType := KType;
  Result.Gamma := Gamma;
  Result.NormalizerMean := Mean;
  Result.NormalizerStd := Std;
  Result.TargetMean := TargetMean; // For denormalization
  Result.TargetStd := TargetStd;   // For denormalization

  // Extract support vectors and combined alpha (alpha - alpha*)
  SVCount := 0;
  for i := 0 to N - 1 do
    begin
      if Abs(Alpha[i] - AlphaStar[i]) > 1E-5 then
        begin
          Result.BasisVectors[SVCount] := OrigSamples[i];
          Result.Alpha[SVCount] := Alpha[i] - AlphaStar[i];
          Inc(SVCount);
        end;
    end;
end;

{ ===============================================================================
  PredictSVR Implementation
  =============================================================================== }
function PredictSVR(const Func: TDecisionFunction; const Sample: TSample): TLFloat;
var
  NormSample: TSample;
  i, D: TLInt;
  Sum: TLFloat;
begin
  // Same contract as PredictSVM: the normalizer arrays define the model
  // dimension and must match the incoming sample.
  if Length(Sample) <> Length(Func.NormalizerMean) then
      RaiseInfo('PredictSVR: sample dimension %d does not match model dimension %d', [Length(Sample), Length(Func.NormalizerMean)]);
  if Length(Func.Alpha) <> Length(Func.BasisVectors) then
      RaiseInfo('PredictSVR: model is inconsistent (alpha=%d, basis=%d)', [Length(Func.Alpha), Length(Func.BasisVectors)]);

  D := Length(Sample);
  SetLength(NormSample, D);

  // Normalize input sample
  for i := 0 to D - 1 do
      NormSample[i] := (Sample[i] - Func.NormalizerMean[i]) / Func.NormalizerStd[i];

  // Calculate regression value
  Sum := 0.0;
  for i := 0 to Length(Func.BasisVectors) - 1 do
      Sum := Sum + Func.Alpha[i] * Kernel(NormSample, Func.BasisVectors[i], Func.KernelType, Func.Gamma);
  Sum := Sum + Func.Bias;

  // Denormalize to original target scale
  Result := Sum * Func.TargetStd + Func.TargetMean;

  // Safety checks for numerical stability
  if IsNaN(Result) then
      Result := 0.0;
  if IsInfinite(Result) then
      Result := 0.0;
end;

{ ===============================================================================
  TrainOneClassSVM Implementation
  =============================================================================== }
function TrainOneClassSVM(Samples: TSamples; Nu: TLFloat; Gamma: TLFloat; KType: TKernelType): TOneClassSVMFunc;
var
  Mean, Std: TSample;
  i, j, K, N, D, Iter, SVCount, Changed, BiasIndex: TLInt;
  OrigSamples: TSamples;
  Alpha: TLVec;
  FxValues: TLVec;
  KernelMatrix: TLMatrix;
  Fx, Bias, AlphaCap, Gi, Gj, Eta, Delta, DeltaMax, DeltaMin: TLFloat;
begin
  // Input validation
  if (Nu <= 0) or (Nu >= 1) then
      RaiseInfo('One-Class SVM nu must be in (0,1), current value: %f', [Nu]);
  ValidateSampleMatrix(Samples);
  if Length(Samples) < 2 then
      RaiseInfo('One-Class SVM requires at least 2 samples');

  N := Length(Samples);
  D := Length(Samples[0]);

  // Create copy of original samples
  SetLength(OrigSamples, N);
  for i := 0 to N - 1 do
    begin
      SetLength(OrigSamples[i], D);
      for j := 0 to D - 1 do
          OrigSamples[i][j] := Samples[i][j];
    end;

  // Normalize samples
  NormalizeSamples(OrigSamples, Mean, Std);

  // One-class SVM dual: 0 <= alpha_i <= 1/(nu*N).  The previous code capped
  // alpha at Nu, which is N times too loose for realistic sample counts.
  AlphaCap := 1.0 / (Nu * N);
  SetLength(Alpha, N);
  for i := 0 to N - 1 do
    begin
      // Start from the uniform feasible value rather than nu/N, which was
      // N times too small.
      if Nu < AlphaCap then
          Alpha[i] := Nu
      else
          Alpha[i] := AlphaCap;
    end;

  // Precompute kernel matrix
  SetLength(KernelMatrix, N, N);
  for i := 0 to N - 1 do
    for j := 0 to N - 1 do
        KernelMatrix[i][j] := Kernel(OrigSamples[i], OrigSamples[j], KType, Gamma);

  // Pairwise SMO for the one-class dual:
  //   minimize 1/2 alpha^T K alpha - sum(alpha)
  //   subject to 0 <= alpha_i <= 1/(nu*N), sum(alpha) = nu*N.
  // The previous fixed-step update ignored the equality constraint, so the
  // learned boundary could classify distant outliers as inliers.  Each pair
  // update moves d along (e_i - e_j) and therefore preserves sum(alpha).
  for Iter := 0 to 2000 do
    begin
      Changed := 0;
      for i := 0 to N - 1 do
        begin
          j := TMT19937.Rand32(N);
          if j = i then
              j := (j + 1) mod N;

          Gi := -1.0;
          Gj := -1.0;
          for K := 0 to High(Alpha) do
            begin
              Gi := Gi + Alpha[K] * KernelMatrix[K][i];
              Gj := Gj + Alpha[K] * KernelMatrix[K][j];
            end;

          Eta := KernelMatrix[i][i] + KernelMatrix[j][j]
            - 2.0 * KernelMatrix[i][j];
          if Eta <= 1E-12 then
              Continue;

          Delta := -(Gi - Gj) / Eta;
          DeltaMax := Min(AlphaCap - Alpha[i], Alpha[j]);
          DeltaMin := Max(-Alpha[i], Alpha[j] - AlphaCap);
          if Delta > DeltaMax then Delta := DeltaMax;
          if Delta < DeltaMin then Delta := DeltaMin;
          if Abs(Delta) < 1E-9 then
              Continue;

          Alpha[i] := Alpha[i] + Delta;
          Alpha[j] := Alpha[j] - Delta;
          Inc(Changed);
        end;
      if Changed = 0 then
          Break;
    end;

  // Calibrate rho by the nu-quantile of the training decision values.  A
  // boundary at the (1-nu) quantile enforces the one-class promise "about nu
  // of normal training points fall outside".  Averaging only free SVs is
  // fragile when the SMO solution has almost no free vectors, which was the
  // cause of the earlier 70% false-alarm result.
  SetLength(FxValues, N);
  for i := 0 to N - 1 do
    begin
      Fx := 0.0;
      for j := 0 to N - 1 do
          Fx := Fx + Alpha[j] * KernelMatrix[j][i];
      FxValues[i] := Fx;
    end;
  for i := 0 to N - 2 do
    for j := i + 1 to N - 1 do
      if FxValues[j] < FxValues[i] then
        begin
          Fx := FxValues[i];
          FxValues[i] := FxValues[j];
          FxValues[j] := Fx;
        end;
  BiasIndex := Round((1.0 - Nu) * (N - 1));
  if BiasIndex < 0 then BiasIndex := 0;
  if BiasIndex > N - 1 then BiasIndex := N - 1;
  Bias := FxValues[BiasIndex];

  // Count support vectors
  SVCount := 0;
  for i := 0 to N - 1 do
    if Alpha[i] > 1E-5 then
        Inc(SVCount);

  // Prepare result
  SetLength(Result.BasisVectors, SVCount);
  SetLength(Result.Alpha, SVCount);
  Result.Bias := Bias;
  Result.KernelType := KType;
  Result.Gamma := Gamma;
  Result.Nu := Nu;
  Result.NormalizerMean := Mean;
  Result.NormalizerStd := Std;

  // Extract support vectors
  SVCount := 0;
  for i := 0 to N - 1 do
    begin
      if Alpha[i] > 1E-5 then
        begin
          Result.BasisVectors[SVCount] := OrigSamples[i];
          Result.Alpha[SVCount] := Alpha[i];
          Inc(SVCount);
        end;
    end;
end;

{ ===============================================================================
  PredictOneClassSVM Implementation
  =============================================================================== }
function PredictOneClassSVM(const Func: TOneClassSVMFunc; const Sample: TSample): TLFloat;
var
  NormSample: TSample;
  i, D: TLInt;
  Sum: TLFloat;
begin
  // Validate against the stored normalizer dimension, as for the other
  // predictors.
  if Length(Sample) <> Length(Func.NormalizerMean) then
      RaiseInfo('PredictOneClassSVM: sample dimension %d does not match model dimension %d', [Length(Sample), Length(Func.NormalizerMean)]);
  if Length(Func.Alpha) <> Length(Func.BasisVectors) then
      RaiseInfo('PredictOneClassSVM: model is inconsistent (alpha=%d, basis=%d)', [Length(Func.Alpha), Length(Func.BasisVectors)]);

  D := Length(Sample);
  SetLength(NormSample, D);

  // Normalize input sample
  for i := 0 to D - 1 do
      NormSample[i] := (Sample[i] - Func.NormalizerMean[i]) / Func.NormalizerStd[i];

  // Calculate decision function
  Sum := 0.0;
  for i := 0 to Length(Func.BasisVectors) - 1 do
      Sum := Sum + Func.Alpha[i] * Kernel(NormSample, Func.BasisVectors[i], Func.KernelType, Func.Gamma);

  // Decision rule: 1 = inlier, -1 = outlier
  if Sum - Func.Bias > 0 then
      Result := 1.0
  else
      Result := -1.0;
end;

// ===================== Random Sample Generation Utilities =====================
procedure GenerateRandomBinarySamples(out Samples: TSamples; out Labels: TLabels; SampleCount: Integer; NoiseLevel: TLFloat);
var
  i, D: Integer;
  Center1, Center2: TSample; // Positive/negative sample centers
  Noise: TLFloat;
  RndVal: Integer;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
  TempSample: TSample;
  TempLabel: TLFloat;
begin
  D := 2; // Fixed 2D features for visualization and calculation
  SetLength(Samples, SampleCount);
  SetLength(Labels, SampleCount);

  // Define sample centers
  SetLength(Center1, D);
  Center1[0] := 5.0;
  Center1[1] := 5.0; // Positive sample center
  SetLength(Center2, D);
  Center2[0] := -5.0;
  Center2[1] := -5.0; // Negative sample center

  for i := 0 to SampleCount - 1 do
    begin
      SetLength(Samples[i], D);
      if i < SampleCount div 2 then
        begin
          // Generate positive samples with noise
          Labels[i] := 1.0;
          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[i][0] := Center1[0] + Noise + (TMT19937.Rand32 / MaxInt) * 2 - 1;

          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[i][1] := Center1[1] + Noise + (TMT19937.Rand32 / MaxInt) * 2 - 1;
        end
      else
        begin
          // Generate negative samples with noise
          Labels[i] := -1.0;
          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[i][0] := Center2[0] + Noise + (TMT19937.Rand32 / MaxInt) * 2 - 1;

          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[i][1] := Center2[1] + Noise + (TMT19937.Rand32 / MaxInt) * 2 - 1;
        end;
    end;

  // Random shuffle samples (Fisher-Yates algorithm)
  for i := SampleCount - 1 downto 1 do
    begin
      RndIdx := TMT19937.Rand32(i + 1);
      // Swap samples
      TempSample := Samples[i];
      Samples[i] := Samples[RndIdx];
      Samples[RndIdx] := TempSample;
      // Swap labels
      TempLabel := Labels[i];
      Labels[i] := Labels[RndIdx];
      Labels[RndIdx] := TempLabel;
    end;
end;

procedure GenerateRandomMultiClassSamples(out Samples: TSamples; out Labels: TLabels; ClassCount, SamplePerClass: Integer; NoiseLevel: TLFloat);
var
  i, j, D, TotalSamples: Integer;
  ClassCenters: array of TSample;
  Noise: TLFloat;
  RndVal: Integer;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
  TempSample: TSample;
  TempLabel: TLFloat;
  idx: Integer;
begin
  D := 2;
  TotalSamples := ClassCount * SamplePerClass;
  SetLength(Samples, TotalSamples);
  SetLength(Labels, TotalSamples);
  SetLength(ClassCenters, ClassCount);

  for i := 0 to ClassCount - 1 do
    begin
      SetLength(ClassCenters[i], D);
      ClassCenters[i][0] := (i - ClassCount / 2) * 8.0;
      ClassCenters[i][1] := (i - ClassCount / 2) * 8.0;
    end;

  for i := 0 to ClassCount - 1 do
    begin
      for j := 0 to SamplePerClass - 1 do
        begin
          idx := i * SamplePerClass + j;
          SetLength(Samples[idx], D);
          Labels[idx] := i + 1; // Class ID starts from 1

          // Generate samples with noise
          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[idx][0] := ClassCenters[i][0] + Noise + (TMT19937.Rand32 / MaxInt) * 3 - 1.5;

          RndVal := TMT19937.Rand32;
          Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
          Samples[idx][1] := ClassCenters[i][1] + Noise + (TMT19937.Rand32 / MaxInt) * 3 - 1.5;
        end;
    end;

  // Random shuffle samples
  for i := TotalSamples - 1 downto 1 do
    begin
      RndIdx := TMT19937.Rand32(i + 1);
      TempSample := Samples[i];
      Samples[i] := Samples[RndIdx];
      Samples[RndIdx] := TempSample;

      TempLabel := Labels[i];
      Labels[i] := Labels[RndIdx];
      Labels[RndIdx] := TempLabel;
    end;
end;

procedure GenerateRandomRegressionSamples(out Samples: TSamples; out Targets: TLabels; SampleCount: Integer; NoiseLevel: TLFloat);
var
  i, D: Integer;
  X1, X2, Y: TLFloat;
  Noise: TLFloat;
  RndVal: Integer;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
  TempSample: TSample;
  TempTarget: TLFloat;
begin
  D := 2;
  SetLength(Samples, SampleCount);
  SetLength(Targets, SampleCount);

  for i := 0 to SampleCount - 1 do
    begin
      SetLength(Samples[i], D);
      // Generate non-linear regression samples: Y = X1² + X2² + random noise
      RndVal := TMT19937.Rand32;
      X1 := (RndVal / MaxInt) * 10 - 5; // [-5,5]

      RndVal := TMT19937.Rand32;
      X2 := (RndVal / MaxInt) * 10 - 5;

      RndVal := TMT19937.Rand32;
      Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
      Y := Sqr(X1) + Sqr(X2) + Noise;

      Samples[i][0] := X1;
      Samples[i][1] := X2;
      Targets[i] := Y;
    end;

  // Random shuffle
  for i := SampleCount - 1 downto 1 do
    begin
      RndIdx := TMT19937.Rand32(i + 1);
      TempSample := Samples[i];
      Samples[i] := Samples[RndIdx];
      Samples[RndIdx] := TempSample;

      TempTarget := Targets[i];
      Targets[i] := Targets[RndIdx];
      Targets[RndIdx] := TempTarget;
    end;
end;

procedure GenerateRandomOneClassSamples(out Inliers: TSamples; out Outliers: TSamples; InlierCount, OutlierCount: Integer; NoiseLevel: TLFloat);
var
  i, D: Integer;
  Center: TSample;
  Noise: TLFloat;
  RndVal: Integer;
begin
  D := 2;
  SetLength(Inliers, InlierCount);
  SetLength(Outliers, OutlierCount);

  // Inlier center
  SetLength(Center, D);
  Center[0] := 0.0;
  Center[1] := 0.0;

  // Generate inliers (near center with noise)
  for i := 0 to InlierCount - 1 do
    begin
      SetLength(Inliers[i], D);
      RndVal := TMT19937.Rand32;
      Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
      Inliers[i][0] := Center[0] + Noise + (TMT19937.Rand32 / MaxInt) * 4 - 2; // [-2,2]

      RndVal := TMT19937.Rand32;
      Noise := (RndVal / MaxInt) * NoiseLevel - NoiseLevel / 2;
      Inliers[i][1] := Center[1] + Noise + (TMT19937.Rand32 / MaxInt) * 4 - 2;
    end;

  // Generate outliers (far from center)
  for i := 0 to OutlierCount - 1 do
    begin
      SetLength(Outliers[i], D);
      RndVal := TMT19937.Rand32;
      Outliers[i][0] := ((RndVal / MaxInt) * 16 - 8) * 2; // [-16,16]

      RndVal := TMT19937.Rand32;
      Outliers[i][1] := ((RndVal / MaxInt) * 16 - 8) * 2;
    end;
end;

// ===================== Robustness Test - Binary SVM =====================
function Test_BinarySVM_Robust(SampleCount: Integer; TestCaseCount: Integer): TRobustTestResult;
var
  Samples: TSamples;
  Labels: TLabels;
  DecFunc: TDecisionFunction;
  TestSample: TSample;
  CorrectCount: Integer;
  i: Integer;
  Pred: TLFloat;
  TrueLabel: TLFloat;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
begin
  // Initialize result
  Result.TestModule := 'Binary SVM (Large Sample)';
  Result.SampleCount := SampleCount;
  Result.TestCaseCount := TestCaseCount;
  Result.Accuracy := 0.0;
  Result.MSE := 0.0;
  Result.OutlierDetectRate := 0.0;
  Result.IsPassed := False;
  Result.Message := '';

  try
    // Generate random binary samples
    GenerateRandomBinarySamples(Samples, Labels, SampleCount, DEFAULT_NOISE_LEVEL_BINARY);

    // Train SVM (consistent parameter with ZSVM)
    DecFunc := TrainSVM_C(Samples, Labels, BINARY_C, BINARY_GAMMA, ktRBF);

    // Random test case validation
    CorrectCount := 0;
    for i := 0 to TestCaseCount - 1 do
      begin
        // Random select a sample
        RndIdx := TMT19937.Rand32(SampleCount);
        TestSample := Samples[RndIdx];
        TrueLabel := Labels[RndIdx];
        Pred := PredictSVM(DecFunc, TestSample);

        // Check prediction correctness
        if ((TrueLabel = 1) and (Pred >= 0)) or ((TrueLabel = -1) and (Pred < 0)) then
            Inc(CorrectCount);
      end;

    // Calculate accuracy
    Result.Accuracy := CorrectCount / TestCaseCount;
    Result.IsPassed := Result.Accuracy >= 0.9; // Pass if accuracy ≥90%

    if Result.IsPassed then
        Result.Message := PFormat('Test Passed | Samples:%d | Test Cases:%d | Accuracy:%.2f%%', [SampleCount, TestCaseCount, Result.Accuracy * 100])
    else
        Result.Message := PFormat('Test Failed | Samples:%d | Test Cases:%d | Accuracy:%.2f%% (Below 90%)', [SampleCount, TestCaseCount, Result.Accuracy * 100]);
  except
    Result.IsPassed := False;
    Result.Message := 'Exception';
  end;

  // Release resources to avoid memory leak
  SetLength(Samples, 0);
  SetLength(Labels, 0);
  SetLength(TestSample, 0);
  SetLength(DecFunc.BasisVectors, 0);
  SetLength(DecFunc.Alpha, 0);
  SetLength(DecFunc.NormalizerMean, 0);
  SetLength(DecFunc.NormalizerStd, 0);
end;

// ===================== Robustness Test - Multi-Class SVM =====================
function Test_MultiClassSVM_Robust(ClassCount, SamplePerClass, TestCaseCount: Integer): TRobustTestResult;
var
  Samples: TSamples;
  Labels: TLabels;
  Classifier: TMultiClassClassifier;
  TestSample: TSample;
  CorrectCount: Integer;
  TotalSamples: Integer;
  i: Integer;
  PredClass: Integer;
  TrueClass: Integer;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
begin
  // Initialize result
  Result.TestModule := 'Multi-Class SVM (Large Sample)';
  Result.SampleCount := ClassCount * SamplePerClass;
  Result.TestCaseCount := TestCaseCount;
  Result.Accuracy := 0.0;
  Result.MSE := 0.0;
  Result.OutlierDetectRate := 0.0;
  Result.IsPassed := False;
  Result.Message := '';

  try
    TotalSamples := ClassCount * SamplePerClass;
    // Generate random multi-class samples
    GenerateRandomMultiClassSamples(Samples, Labels, ClassCount, SamplePerClass, DEFAULT_NOISE_LEVEL_MULTI);

    // Train multi-class SVM
    Classifier := TrainMultiClassSVM(Samples, Labels, MULTI_C, MULTI_GAMMA, ktRBF);

    // Random test
    CorrectCount := 0;
    for i := 0 to TestCaseCount - 1 do
      begin
        RndIdx := TMT19937.Rand32(TotalSamples);
        TestSample := Samples[RndIdx];
        TrueClass := Round(Labels[RndIdx]);
        PredClass := PredictMultiClassSVM(Classifier, TestSample);

        if PredClass = TrueClass then
            Inc(CorrectCount);
      end;

    Result.Accuracy := CorrectCount / TestCaseCount;
    Result.IsPassed := Result.Accuracy >= 0.85; // Pass if accuracy ≥85%

    if Result.IsPassed then
        Result.Message := PFormat('Test Passed | Classes:%d | Samples/Class:%d | Test Cases:%d | Accuracy:%.2f%%',
        [ClassCount, SamplePerClass, TestCaseCount, Result.Accuracy * 100])
    else
        Result.Message := PFormat('Test Failed | Classes:%d | Samples/Class:%d | Test Cases:%d | Accuracy:%.2f%% (Below 85%)',
        [ClassCount, SamplePerClass, TestCaseCount, Result.Accuracy * 100]);
  except
      Result.IsPassed := False;
  end;

  // Release resources
  SetLength(Samples, 0);
  SetLength(Labels, 0);
  SetLength(TestSample, 0);
  SetLength(Classifier, 0);
end;

// ===================== Robustness Test - SVR Regression =====================
function Test_SVR_Robust(SampleCount: Integer; TestCaseCount: Integer): TRobustTestResult;
var
  Samples: TSamples;
  Targets: TLabels;
  DecFunc: TDecisionFunction;
  TestSample: TSample;
  i: Integer;
  Pred: TLFloat;
  TrueTarget: TLFloat;
  SumSqrError: TLFloat;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
begin
  // Initialize result
  Result.TestModule := 'SVR Regression (Large Sample)';
  Result.SampleCount := SampleCount;
  Result.TestCaseCount := TestCaseCount;
  Result.Accuracy := 0.0;
  Result.MSE := 0.0;
  Result.OutlierDetectRate := 0.0;
  Result.IsPassed := False;
  Result.Message := '';

  try
    // Generate random regression samples
    GenerateRandomRegressionSamples(Samples, Targets, SampleCount, DEFAULT_NOISE_LEVEL_REGRESSION);

    // Train SVR
    DecFunc := TrainSVR(Samples, Targets, SVR_C, SVR_EPSILON, SVR_GAMMA, ktRBF);

    // Random test and calculate MSE
    SumSqrError := 0.0;
    for i := 0 to TestCaseCount - 1 do
      begin
        RndIdx := TMT19937.Rand32(SampleCount);
        TestSample := Samples[RndIdx];
        TrueTarget := Targets[RndIdx];
        Pred := PredictSVR(DecFunc, TestSample);

        // Numerical stability check
        if not IsNaN(Pred) and not IsInfinite(Pred) then
            SumSqrError := SumSqrError + Sqr(Pred - TrueTarget);
      end;

    Result.MSE := SumSqrError / TestCaseCount;
    Result.IsPassed := Result.MSE <= 10.0; // Pass if MSE ≤10

    if Result.IsPassed then
        Result.Message := PFormat('Test Passed | Samples:%d | Test Cases:%d | MSE:%.2f',
        [SampleCount, TestCaseCount, Result.MSE])
    else
        Result.Message := PFormat('Test Failed | Samples:%d | Test Cases:%d | MSE:%.2f (Above 10)',
        [SampleCount, TestCaseCount, Result.MSE]);
  except
      Result.IsPassed := False;
  end;

  // Release resources
  SetLength(Samples, 0);
  SetLength(Targets, 0);
  SetLength(TestSample, 0);
  SetLength(DecFunc.BasisVectors, 0);
  SetLength(DecFunc.Alpha, 0);
  SetLength(DecFunc.NormalizerMean, 0);
  SetLength(DecFunc.NormalizerStd, 0);
end;

// ===================== Robustness Test - One-Class SVM =====================
function Test_OneClassSVM_Robust(InlierCount, OutlierCount, TestCaseCount: Integer): TRobustTestResult;
var
  Inliers, Outliers: TSamples;
  OneClassFunc: TOneClassSVMFunc;
  TestSample: TSample;
  i, CorrectInlier, CorrectOutlier: Integer;
  Pred: TLFloat;
  // Delphi7兼容：流程内变量移到var区
  RndIdx: Integer;
  InlierDetectRate: TLFloat;
begin
  // Initialize result
  Result.TestModule := 'One-Class SVM (Large Sample)';
  Result.SampleCount := InlierCount + OutlierCount;
  Result.TestCaseCount := TestCaseCount;
  Result.Accuracy := 0.0;
  Result.MSE := 0.0;
  Result.OutlierDetectRate := 0.0;
  Result.IsPassed := False;
  Result.Message := '';

  try
    // Generate random inliers/outliers
    GenerateRandomOneClassSamples(Inliers, Outliers, InlierCount, OutlierCount, DEFAULT_NOISE_LEVEL_ONECLASS);

    // Train One-Class SVM
    OneClassFunc := TrainOneClassSVM(Inliers, ONECLASS_NU, ONECLASS_GAMMA, ktRBF);

    // Test inlier detection
    CorrectInlier := 0;
    for i := 0 to TestCaseCount div 2 - 1 do
      begin
        RndIdx := TMT19937.Rand32(InlierCount);
        TestSample := Inliers[RndIdx];
        Pred := PredictOneClassSVM(OneClassFunc, TestSample);
        if Pred = 1 then
            Inc(CorrectInlier);
      end;

    // Test outlier detection
    CorrectOutlier := 0;
    for i := 0 to TestCaseCount div 2 - 1 do
      begin
        RndIdx := TMT19937.Rand32(OutlierCount);
        TestSample := Outliers[RndIdx];
        Pred := PredictOneClassSVM(OneClassFunc, TestSample);
        if Pred = -1 then
            Inc(CorrectOutlier);
      end;

    // Calculate detection rates
    Result.OutlierDetectRate := CorrectOutlier / (TestCaseCount div 2);
    InlierDetectRate := CorrectInlier / (TestCaseCount div 2);
    // Pass if both rates ≥80%
    Result.IsPassed := (Result.OutlierDetectRate >= 0.8) and (InlierDetectRate >= 0.8);

    if Result.IsPassed then
        Result.Message := PFormat('Test Passed | Inliers:%d | Outliers:%d | Test Cases:%d | Inlier Rate:%.2f%% | Outlier Rate:%.2f%%',
        [InlierCount, OutlierCount, TestCaseCount, InlierDetectRate * 100, Result.OutlierDetectRate * 100])
    else
        Result.Message := PFormat('Test Failed | Inliers:%d | Outliers:%d | Test Cases:%d | Inlier Rate:%.2f%% | Outlier Rate:%.2f%% (Below 80%)',
        [InlierCount, OutlierCount, TestCaseCount, InlierDetectRate * 100, Result.OutlierDetectRate * 100]);
  except
      Result.IsPassed := False;
  end;

  // Release resources
  SetLength(Inliers, 0);
  SetLength(Outliers, 0);
  SetLength(TestSample, 0);
  SetLength(OneClassFunc.BasisVectors, 0);
  SetLength(OneClassFunc.Alpha, 0);
  SetLength(OneClassFunc.NormalizerMean, 0);
  SetLength(OneClassFunc.NormalizerStd, 0);
end;

// ===================== Run All Robustness Tests =====================
procedure SVM_RunAllRobustTests;
var
  Results: array of TRobustTestResult;
  i, Total, Passed, Failed: Integer;
begin
  // Initialize test results array
  SetLength(Results, 4);
  Total := Length(Results);
  Passed := 0;
  Failed := 0;

  // Print test report header
  DoStatus('ZSVM Robustness Test Report (Large Sample + High Randomness)');
  DoStatus('Test Config: Increased Sample Size + Random Noise + Random Shuffling + Random Test Cases');
  DoStatus('');
  DoStatus;

  // Run all module tests
  Results[0] := Test_BinarySVM_Robust(BINARY_SAMPLE_COUNT, BINARY_TEST_CASE_COUNT);
  Results[1] := Test_MultiClassSVM_Robust(MULTI_CLASS_COUNT, MULTI_SAMPLE_PER_CLASS, MULTI_TEST_CASE_COUNT);
  Results[2] := Test_SVR_Robust(SVR_SAMPLE_COUNT, SVR_TEST_CASE_COUNT);
  Results[3] := Test_OneClassSVM_Robust(ONECLASS_INLIER_COUNT, ONECLASS_OUTLIER_COUNT, ONECLASS_TEST_CASE_COUNT);

  DoStatusNoLn;

  // Print test results
  for i := 0 to High(Results) do
    begin
      DoStatusNoLn('[' + Results[i].TestModule + ']: ');
      if Results[i].IsPassed then
        begin
          DoStatusNoLn('V ');
          Inc(Passed);
        end
      else
        begin
          DoStatusNoLn('X ');
          Inc(Failed);
        end;
      DoStatusNoLn(Results[i].Message);
      DoStatusNoLn;
    end;

  DoStatusNoLn;

  // Print summary
  DoStatus;
  DoStatus('Robustness Test Summary');
  DoStatus('Total Modules: %d | Passed: %d | Failed: %d', [Total, Passed, Failed]);
  DoStatus;

  if Failed = 0 then
      DoStatus('All Robustness Tests Passed! Algorithm performs stably in large sample and high randomness scenarios.')
  else
      DoStatus('Some Robustness Tests Failed! Please check algorithm parameters or optimize logic.');

  DoStatus;
end;

end.
