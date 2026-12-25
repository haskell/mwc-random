{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImplicitParams   #-}
{-# LANGUAGE LambdaCase       #-}
{-# LANGUAGE RankNTypes       #-}
{-# LANGUAGE ViewPatterns     #-}
-- |
module TST.Distr (tests) where

import Control.Monad
import Data.List (sort)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MVU
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Numeric.SpecFunctions (erfc,invErfc,incompleteGamma,incompleteBeta,logFactorial,logChoose,log1p,expm1)

import TST.Utils
import System.Random.Stateful
import System.Random.MWC
import System.Random.MWC.Distributions


tests :: (CtxStatTest) => GenIO -> TestTree
tests g0 = testGroup "Distributions"
  [ testGroup "exponential"
    [ testProperty "PDF" prop_Exponential
    , testCase "endpoints" exponentialEndpoint
    ]
  , testGroup "poisson"
    [ testCase "lambda=0" $ do
        n <- poisson 0 g0
        0 @=? n
    , testProperty "mean and variance" $ prop_poissonMeanAndVar
    , testProperty "PMF" $ prop_Poisson_PMF
    ]
  , testGroup "geometric"
    [ testProperty "PMF" $ prop_geometric_PMF
    ]
  , testGroup "binomial"
    [ testProperty "PMF"           $ prop_binomial_PMF
    , testProperty "beta-binomial" $ prop_betaBinomialMean
    ]
  , testGroup "beta"
    [ testProperty "CDF" $ prop_Beta
    ]
  , testGroup "Weibull"
    [ testProperty "PDF" $ prop_Weibull
    ]
  , testGroup "StudentT"
    [ testProperty "PDF" $ prop_Student
    ]
  , testGroup "gamma"
    [ testProperty "CDF" $ prop_Gamma
    ]
  , testGroup "chiSquare"
    [ testProperty "CDF" $ prop_ChiSquare
    ]
  , testGroup "normal"
    [ testProperty "standard" $ prop_Standard
    , testProperty "normal"   $ prop_Normal
    ]
  ]

----------------------------------------------------------------
-- Exponential
----------------------------------------------------------------

exponentialEndpoint :: IO ()
exponentialEndpoint = propertyAtEndpoints (exponential 1)
  (\x -> strictlyNonnegative x
      && not (isInfinite x))

prop_Exponential :: CtxStatTest => Property
prop_Exponential = property $ do
  k <- choose (0.01, 100)
  pure $ counterexample ("k = " ++ show k)
       $ andersonDarling
           (exponential k)
           (\x -> log $ negate $ expm1 (-k * x))
           (\x -> -k * x)


----------------------------------------------------------------
-- Poisson
----------------------------------------------------------------

prop_poissonMeanAndVar :: CtxStatTest => Property
prop_poissonMeanAndVar = property $ do
  seed <- arbitrary
  λ    <- choose (0.25, 1000)
  pure $ ioProperty $ do
    gen <- restore seed
    ks  <- replicateM n_samples $ poisson λ gen
    -- Mean-like statistic.
    --
    -- It's Poisson distributed with λ=lambda * n_samples.
    -- Normal approximation for quantiles works acceptably here
    let sum_k = fromIntegral $ sum ks
        n     = fromIntegral n_samples
        n1    = λ*n - z_num * sqrt (λ*n)
        n2    = λ*n + z_num * sqrt (λ*n)
    -- Variance-like. Again we'll use normal distribution:
    --   μ  = N·λ
    --   σ² = N·(λ + 2λ²)
    let v  = sum [ sqr (fromIntegral k - λ) | k <- ks ]
        v1 = n*λ - z_num * sqrt (n*(λ + 2 * (sqr λ)))
        v2 = n*λ + z_num * sqrt (n*(λ + 2 * (sqr λ)))
    pure
      $ counterexample ("seed   = " ++ show seed)
      $ counterexample ("lambda = " ++ show λ)
      $ counterexample ("sum(k) = " ++ show sum_k)
      $ counterexample ("var    = " ++ show v)
      $ (sum_k >= n1) && (sum_k <= n2) && (v >= v1) && (v <= v2)
  where
    n_samples = 100 * n_per_bin
    sqr x = x * x
    z_num = invErfc p_val * sqrt 2 -- Quantile for standard normal
    --
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val

-- Likelihood ratio test for Poisson distribution. We build histogram
-- by moving all values >λ+2σ into overflow bin.
prop_Poisson_PMF :: CtxStatTest => Property
prop_Poisson_PMF = property $ do
  lam  <- choose (0, 100.0)                     -- Poisson rate
  let max_n = ceiling $ lam + 2 * sqrt lam -- Maximum histogram bin
  pure $ counterexample ("lambda = " ++ show lam)
       $ chi2test
          (max_n + 1)
          (fmap (min max_n) . poisson lam)
          (\case
              k | k == max_n -> logComlCdfPoisson lam k
                | otherwise  -> logProbPoisson    lam k
          )



----------------------------------------------------------------
-- Geometric
----------------------------------------------------------------

prop_geometric_PMF :: CtxStatTest => Property
prop_geometric_PMF = property $ do
  p <- choose (1e-2, 0.99)
  let max_n = ceiling $ 1/p + 2 * sqrt(1-p)/p
  pure $ counterexample ("p = " ++ show p)
       $ chi2test
          (max_n + 1)
          (fmap (min max_n) . geometric0 p)
          (\case
              k | k == max_n -> log1p (-p) * (fromIntegral k)
                | otherwise  -> log p + log1p (-p) * (fromIntegral k)
          )



----------------------------------------------------------------
-- Binomial
----------------------------------------------------------------

-- Apply likelihood ratio test to binomial generator.
prop_binomial_PMF :: CtxStatTest => Property
prop_binomial_PMF = property $ do
  p       <- choose (0, 1.0) -- Success probability
  n_trial <- choose (2, 100) -- Number of trials in binomial distribution
  pure $ counterexample ("p     = " ++ show p)
       $ counterexample ("N     = " ++ show n_trial)
       $ chi2test
           (n_trial+1)
           (binomial n_trial p)
           (logProbBinomial n_trial p)

prop_betaBinomialMean :: CtxStatTest => Property
prop_betaBinomialMean = property $ do
  α    <- choose (0.1, 600)
  β     <- choose (0.1, 400)
  n_trials <- choose (4, 100)
  seed  <- arbitrary
  pure $ ioProperty $ do
    g  <- restore seed
    ns <- replicateM n_samples $ betaBinomial α β n_trials g
    let mu_sample = fromIntegral (sum ns) / fromIntegral n_samples
        n         = fromIntegral n_trials
        mu_theory = n * α / (α + β)
        std       = sqrt ( (n*α*β)*(α + β + n) / (α + β + 1)) / (α + β)
    pure $ counterexample ("alpha     = " ++ show α)
         $ counterexample ("beta      = " ++ show β)
         $ counterexample ("N[trials] = " ++ show n_trials)
         $ abs (mu_theory - mu_sample) / std < z_num
  where
    z_num     = invErfc p_val * sqrt 2 -- Quantile for standard normal
    n_samples = n_per_bin * 100
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val

-- We can test two for the price of one
betaBinomial :: StatefulGen g m =>
                Double -> Double -> Int -> g -> m Int
betaBinomial a b n g = do
  p <- beta a b g
  binomial n p g


----------------------------------------------------------------
-- Beta
----------------------------------------------------------------

prop_Beta :: CtxStatTest => Property
prop_Beta = property $ do
  -- NOTE: We use relatively narrow range of parameter values to avoid
  --       problems with incompleteBeta
  alpha <- choose (0.5, 30)
  beta_ <- choose (0.5, 30)
  pure $ counterexample ("alpha = " ++ show alpha)
       $ counterexample ("beta  = " ++ show beta_)
       $ andersonDarling
           (beta alpha beta_)
           (\x -> log   $ incompleteBeta alpha beta_ x)
           (\x -> log1p $ negate $ incompleteBeta alpha beta_ x)


----------------------------------------------------------------
-- Weibull
----------------------------------------------------------------

prop_Weibull :: CtxStatTest => Property
prop_Weibull = property $ do
  lam <- choose (0.1, 100)
  k   <- choose (0.1, 10)
  pure $ counterexample ("k      = " ++ show k)
       $ counterexample ("lambda = " ++ show lam)
       $ andersonDarling
           (weibull k lam)
           (\x -> log $ -expm1(-(x/lam)**k))
           (\x -> -(x/lam)**k )


----------------------------------------------------------------
-- Student T
----------------------------------------------------------------

prop_Student :: CtxStatTest => Property
prop_Student = property $ do
  df <- choose (0.1, 100)
  pure $ counterexample ("ndf = " ++ show df)
       $ andersonDarling
           (tStudent df)
           (log . cumulativeStudentT      df)
           (log . complCumulativeStudentT df)


----------------------------------------------------------------
-- Gamma
----------------------------------------------------------------

prop_Gamma :: CtxStatTest => Property
prop_Gamma = property $ do
  shape <- choose (0.1, 100)
  theta <- choose (0.1, 100)
  pure $ counterexample ("shape = " ++ show shape)
       $ counterexample ("scale = " ++ show theta)
       $ andersonDarling
           (gamma shape theta)
           (\x -> log   $ incompleteGamma shape (x / theta))
           (\x -> log1p $ negate $ incompleteGamma shape (x / theta))


----------------------------------------------------------------
-- Normal
----------------------------------------------------------------

prop_Standard :: CtxStatTest => Property
prop_Standard =
  andersonDarling
    standard
    logNormalCDF
    (logNormalCDF . negate)

prop_Normal :: CtxStatTest => Property
prop_Normal = property $ do
  mu    <- choose (-100, 100)
  sigma <- choose (0.1, 100)
  pure $ counterexample ("mean   = " ++ show mu)
       $ counterexample ("stddev = " ++ show sigma)
       $ andersonDarling
           (normal mu sigma)
           (logNormalCDF . (\x -> (x - mu) / sigma))
           (logNormalCDF . (\x -> negate (x - mu) / sigma))



----------------------------------------------------------------
-- Chi-square
----------------------------------------------------------------

prop_ChiSquare :: CtxStatTest => Property
prop_ChiSquare = property $ do
  ndf <- choose (1, 100)
  pure $ counterexample ("ndf = " ++ show ndf)
       $ andersonDarling
           (chiSquare ndf)
           (\x -> log   $ incompleteGamma (fromIntegral ndf / 2) (x / 2))
           (\x -> log1p $ negate $ incompleteGamma (fromIntegral ndf / 2) (x / 2))


----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------

chi2test :: (CtxStatTest) 
         => Int               -- N of bins
         -> (GenIO -> IO Int) -- Generator
         -> (Int -> Double)   -- bin log-probability
         -> Property
chi2test n_bin gen logPMF = property $ do
  seed <- arbitrary
  pure $ ioProperty $ do
    g    <- restore seed
    hist <- do
      buf <- MVU.new n_bin
      replicateM_ n_samples $
        MVU.modify buf (+(1::Int)) =<< gen g
      U.unsafeFreeze buf
    -- Here we compute twice log of likelihood ratio. Alternative
    -- hypothesis is some distribution which fits data perfectly
    --
    -- Asymtotically it's ditributed as χ² with N[bin]-1 degrees of
    -- freedom
    let likelihood _ 0
          = 0
        likelihood k (fromIntegral -> n_obs)
          = n_obs * (log (n_obs / n_samples') - logPMF k)
    let logL = 2 * U.sum (U.imap likelihood hist)
    let significance = 1 - cumulativeChi2 (n_bin - 1) logL
    pure $ counterexample "----"
         $ counterexample ("N[bin] = " ++ show n_bin)
         $ counterexample ("p-val  = " ++ show significance)
         $ counterexample ("chi2   = " ++ show logL)
         $ significance > p_val
  where
    n_samples  = n_bin * n_per_bin
    n_samples' = fromIntegral n_samples
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val


-- Anderson-Darling test. Since we know what distribution we're
-- sampling from we're dealing with completely specified hypothesis
-- and test statistic is distribution independent.
andersonDarling
  :: CtxStatTest
  => (GenIO -> IO Double) -- Generator
  -> (Double -> Double)   -- log CDF
  -> (Double -> Double)   -- log SF  (Survival Function)
  -> Property
andersonDarling gen logCDF logSF = property $ do
  seed <- arbitrary
  pure $ ioProperty $ do
    g  <- restore seed
    xs <- sort <$> replicateM n_samples (gen g)
    let a2 = -n - sum [ (2*i-1)/n * (logCDF x + logSF y)
                      | (i,x,y) <- zip3 [1..] xs (reverse xs)
                      ]

    let significance = andersonDarlingPValue a2
    pure $ counterexample ("A2    = " ++ show a2)
         $ counterexample ("p-val = " ++ show significance)
         $ significance > ?p_val
  where
    n_samples = 50 * n_per_bin         -- somewhat arbitrary choice
    n         = fromIntegral n_samples
    --
    NPerBin n_per_bin = ?n_per_bin


-- Compute critical value using approximation proposed by
-- SinclairSpurr1988. It gives good precision for small p, less than
-- 0.01 or so and easy to compute. We're working with much smaller p.
andersonDarlingPValue :: Double -> PValue
andersonDarlingPValue x
  = PValue $ sqrt (3 / pi) * exp( -x) / sqrt x


-- Check that generated value satisfy property at maximum and minimum
-- values produced by generator. Suitable for generators using
-- inversion method.
propertyAtEndpoints
  :: (forall g. StatefulGen g IO => g -> IO a) -- Generator
  -> (a -> Bool)                               -- Property
  -> IO ()
propertyAtEndpoints gen prop = do
  do x <- gen (ConstGen 0)
     assertBool ("n=0") (prop x)
  do x <- gen (ConstGen maxBound)
     assertBool ("n=maxBound") (prop x)



strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0



----------------------------------------------------------------
-- Distribution parameters
----------------------------------------------------------------

logProbBinomial :: Int -> Double -> Int -> Double
logProbBinomial n p k
  = logChoose n k + log p * k' + log1p (-p) * nk'
  where
    k'  = fromIntegral k
    nk' = fromIntegral $ n - k

logProbPoisson :: Double -> Int -> Double
logProbPoisson lam i = log lam * fromIntegral i - logFactorial i - lam

logComlCdfPoisson :: Double -> Int -> Double
logComlCdfPoisson lam i = log $ incompleteGamma (fromIntegral (i :: Int)) lam

cumulativeChi2 :: Int -> Double -> Double
cumulativeChi2 (fromIntegral -> ndf) x
  | x <= 0    = 0
  | otherwise = incompleteGamma (ndf/2) (x/2)

cumulativeStudentT :: Double -> Double -> Double
cumulativeStudentT ndf x
  | x > 0     = 1 - 0.5 * ibeta
  | otherwise = 0.5 * ibeta
  where
    ibeta = incompleteBeta (0.5 * ndf) 0.5 (ndf / (ndf + x*x))

complCumulativeStudentT :: Double -> Double -> Double
complCumulativeStudentT ndf x
  | x > 0     = 0.5 * ibeta
  | otherwise = 1 - 0.5 * ibeta
  where
    ibeta = incompleteBeta (0.5 * ndf) 0.5 (ndf / (ndf + x*x))

logNormalCDF :: Double -> Double
logNormalCDF x = log $ 0.5 * erfc (-x / sqrt 2)


----------------------------------------------------------------
-- References
--
-- * Anderson, T. W., & Darling, D. A. (1952). Asymptotic theory of
--   certain" goodness of fit" criteria based on stochastic
--   processes. The annals of mathematical statistics, 193-212.
--
-- * Anderson, T. W., & Darling, D. A. (1954). A test of goodness of
--   fit. Journal of the American statistical association, 49(268),
--   765-769.
--
-- * Sinclair, C. D., & Spurr, B. D. (1988). Approximations to the
--   distribution function of the anderson—darling test
--   statistic. Journal of the American Statistical Association,
--   83(404), 1190-1191.
