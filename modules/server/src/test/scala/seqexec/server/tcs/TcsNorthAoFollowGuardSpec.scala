// Copyright (c) 2016-2023 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package seqexec.server.tcs

import seqexec.server.altair.AltairController._
import seqexec.server.tcs.TcsController.{ NodChopTrackingConfig, ProbeTrackingConfig }
import squants.space.Millimeters

/**
 * Hardware safety (kept from REL-4159): in LGS+P1 / LGS+OI seqexec must never write aoFollow, in
 * either direction. Demanding follow there damaged the Altair stage on 2026-07-28.
 */
class TcsNorthAoFollowGuardSpec extends munit.FunSuite {

  private val trackings: List[ProbeTrackingConfig] = List(
    ProbeTrackingConfig.Parked,
    ProbeTrackingConfig.Off,
    ProbeTrackingConfig.Frozen,
    ProbeTrackingConfig.On(NodChopTrackingConfig.Normal)
  )

  List(LgsWithP1, LgsWithOi).foreach { mode =>
    test(s"$mode never writes aoFollow") {
      for {
        c <- trackings
        d <- trackings
      }
        assert(!TcsNorthControllerEpicsAo.writesAoFollow(mode, c, d),
               s"$mode: $c -> $d wrote aoFollow"
        )
    }
  }

  test("Other Altair modes write aoFollow exactly when it changes") {
    val modes = List(AltairOff,
                     Ngs(blend = false, (Millimeters(0.0), Millimeters(0.0))),
                     Lgs(strap = true, sfo = true, (Millimeters(0.0), Millimeters(0.0)))
    )
    for {
      m <- modes
      c <- trackings
      d <- trackings
    }
      assertEquals(TcsNorthControllerEpicsAo.writesAoFollow(m, c, d),
                   c.follow != d.follow,
                   s"$m: $c -> $d"
      )
  }

}
