package com.wbillingsley.handy

/**
  * A munit suite that understands Refs.
  *
  * munit only waits for a test's result if it is a Future. Without this, a test whose body returns a Ref (for instance
  * `for r <- someRef yield assertEquals(r, 2)`) would finish before the Ref completed, and would pass even if the
  * assertion inside it failed. These value transforms make munit wait for (and fail on) Ref, RefOpt and RefMany results.
  */
trait RefFunSuite extends munit.FunSuite {

  override def munitValueTransforms: List[ValueTransform] = super.munitValueTransforms ++ List(
    new ValueTransform("Ref", { case r: Ref[?] => r.toFuture }),
    new ValueTransform("RefOpt", { case r: RefOpt[?] => r.toFutureOpt }),
    new ValueTransform("RefMany", { case r: RefMany[?] => r.collect.toFuture }),
  )

}
