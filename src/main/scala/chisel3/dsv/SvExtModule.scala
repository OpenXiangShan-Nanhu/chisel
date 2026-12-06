// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

/** Declaration of an existing SV module. Supply its implementation to the downstream tool. */
abstract class SvExtModule extends SvModule {
  final override private[chisel3] def _proposedName: String = DsvContext.identifier(desiredName)

  final override private[dsv] def validateSourceMode(): Unit =
    require(headers.isEmpty && dependencies.isEmpty && root.statements.isEmpty,
      s"SvExtModule $defName may only declare parameters and ports")

  private def rejectSource(method: String): Nothing =
    throw new IllegalArgumentException(s"SvExtModule does not support $method")

  final override def addPath(blackBoxPath: String): Unit = rejectSource("addPath")
  final override def addResource(blackBoxResource: String): Unit = rejectSource("addResource")
  final override def setInline(blackBoxName: String, blackBoxInline: String): Unit = rejectSource("setInline")
}
