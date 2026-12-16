module Plutarch.Test.Suite.PlutarchLedgerApi.V1.Value (tests) where

import Plutarch.Internal.Term (punsafeCoerce)
import Plutarch.LedgerApi.Value (PRawValue, PSortedValue, PTokenName)
import Plutarch.LedgerApi.Value qualified as PValue
import Plutarch.Prelude
import Plutarch.Test.Laws (checkLedgerPropertiesValue)
import Plutarch.Test.QuickCheck (propEval)
import Plutarch.Test.Unit (testEval, testEvalFail)
import Plutarch.Test.Utils (precompileTerm, prettyEquals, prettyShow)
import Plutarch.Unsafe (punsafeDowncast)
import PlutusLedgerApi.V1.Orphans (getUtxoValue)
import PlutusLedgerApi.V1.Value qualified as Value
import Test.Tasty (DependencyType (AllSucceed), TestTree, after, testGroup)
import Test.Tasty.QuickCheck (arbitrary, forAllShrinkShow, shrink, testProperty)

tests :: TestTree
tests =
  testGroup
    "Value"
    [ checkLedgerPropertiesValue
    , testGroup
        "Generators sanity tests"
        [ propEval "UtxoValue is sorted" $ \val ->
            precompileTerm PValue.ppromoteToSortedValue
              # pconstant (getUtxoValue val)
              -- FIXME: remove this test case or re-add passertPositive
              -- , propEval "UtxoValue is positive" $ \val ->
              --    precompileTerm PValue.passertPositive # pconstant (getUtxoValue val)
        ]
    , testGroup
        "Ada entry well-formedness"
        [ testEval
            "psingletonSortedValue accepts an Ada entry"
            (PValue.psingletonSortedValue # PValue.padaSymbol # PValue.padaToken # 1)
        , testEvalFail
            "psingletonSortedValue rejects a non-Ada token under the Ada symbol"
            (PValue.psingletonSortedValue # PValue.padaSymbol # tnFixture # 1)
        , testEval
            "psingletonSortedValueData accepts an Ada entry"
            ( PValue.psingletonSortedValueData
                # pdata PValue.padaSymbol
                # pdata PValue.padaToken
                # pdata 1
            )
        , testEvalFail
            "psingletonSortedValueData rejects a non-Ada token under the Ada symbol"
            ( PValue.psingletonSortedValueData
                # pdata PValue.padaSymbol
                # pdata tnFixture
                # pdata 1
            )
        , testEvalFail
            "psingletonLedgerValue rejects a non-Ada token under the Ada symbol"
            (PValue.psingletonLedgerValue # PValue.padaSymbol # tnFixture # 1)
        ]
    , after AllSucceed "$(NF-1) == \"Generators sanity tests\" && $(NF-2) == \"Value\" && $(NF-3) == \"V1\"" $
        testGroup
          "Haskell Equivalents"
          [ testProperty "lt = plt" $
              forAllShrinkShow arbitrary shrink prettyShow $
                \(getUtxoValue -> lhs, getUtxoValue -> rhs) ->
                  Value.lt lhs rhs
                    `prettyEquals` plift
                      ( precompileTerm (plam $ \plhs prhs -> PValue.plt plhs prhs)
                          # (ptoSortedValue # pconstant lhs)
                          # (ptoSortedValue # pconstant rhs)
                      )
          , testProperty "leq = pleq" $
              forAllShrinkShow arbitrary shrink prettyShow $
                \(getUtxoValue -> lhs, getUtxoValue -> rhs) ->
                  Value.leq lhs rhs
                    `prettyEquals` plift
                      ( precompileTerm (plam $ \plhs prhs -> PValue.pleq plhs prhs)
                          # (ptoSortedValue # pconstant lhs)
                          # (ptoSortedValue # pconstant rhs)
                      )
          ]
    ]

ptoSortedValue :: forall (s :: S). Term s (PRawValue :--> PSortedValue)
ptoSortedValue = plam punsafeCoerce

tnFixture :: forall (s :: S). Term s PTokenName
tnFixture = punsafeDowncast $ phexByteStr "deadbeef"
