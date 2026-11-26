module Test.GoMain where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner (runSpec)
import Test.Yoga.Om.Layer.CompositionSpec as Composition
import Test.Yoga.Om.Layer.ErrorChannelSpec as ErrorChannel
import Test.Yoga.Om.Layer.InstancesSpec as Instances
import Test.Yoga.Om.Layer.MemoizationSpec as Memoization
import Test.Yoga.Om.Layer.PureInferenceSpec as PureInference
import Test.Yoga.Om.Layer.RecoveringSpec as Recovering
import Test.Yoga.Om.Layer.RepeatingSpec as Repeating
import Test.Yoga.Om.Layer.ScopedSpec as Scoped
import Test.Yoga.Om.Layer.WireLayersSpec as WireLayers

main :: Effect Unit
main = launchAff_ do
  runSpec [ consoleReporter ] do
    Composition.spec
    ErrorChannel.spec
    Instances.spec
    Memoization.spec
    PureInference.spec
    Recovering.spec
    Repeating.spec
    Scoped.spec
    WireLayers.spec
