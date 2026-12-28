package sjsonnet

import scala.scalanative.unsafe._
import scala.scalanative.unsigned._

@link("crypto")
@extern
private object libcrypto {
  def EVP_get_digestbyname(name: CString): Ptr[Byte] = extern

  def EVP_Digest(
      data: Ptr[Byte],
      count: CSize,
      md: Ptr[Byte],
      size: Ptr[CUnsignedInt],
      tpe: Ptr[Byte],
      impl: Ptr[Byte]
  ): CInt = extern
}

/**
 * Message digests from OpenSSL's libcrypto, for `std.md5` and the `std.sha*` functions.
 *
 * This calls libcrypto directly. The port of `java.security` to Scala Native wraps the same
 * library, but also uses `java.lang.ref.Cleaner`, which can start a thread, and the executable is
 * linked without multithreading support.
 */
private[sjsonnet] object NativeDigest {
  // EVP_MAX_MD_SIZE
  private final val MaxDigestSize = 64

  def digest(algorithm: CString, input: Array[Byte]): Array[Byte] = {
    val md = libcrypto.EVP_get_digestbyname(algorithm)
    val out = stackalloc[Byte](MaxDigestSize)
    val size = stackalloc[CUnsignedInt]()
    val data = if (input.length == 0) null else input.at(0)
    if (
      md == null ||
      libcrypto.EVP_Digest(data, input.length.toCSize, out, size, md, null) != 1
    ) throw new UnsupportedOperationException(s"${fromCString(algorithm)} is not available")

    val result = new Array[Byte]((!size).toInt)
    var i = 0
    while (i < result.length) {
      result(i) = out(i)
      i += 1
    }
    result
  }
}
