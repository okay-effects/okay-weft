package weft.app

/** SHA-256 in plain Scala: the same on the JVM and on Scala Native (which has no `java.security.MessageDigest`), so a version's
 * id is the same wherever the Workshop is read. FIPS 180-4. */
object Sha256:
  private val k: Array[Int] = Array(
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2)

  def digest(data: Array[Byte]): Array[Byte] =
    val h = Array(0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19)
    val padded = (data.length + 9 + 63) / 64 * 64
    val m = new Array[Byte](padded)
    System.arraycopy(data, 0, m, 0, data.length)
    m(data.length) = 0x80.toByte
    val bits = data.length.toLong * 8
    for i <- 0 until 8 do m(padded - 1 - i) = ((bits >>> (8 * i)) & 0xff).toByte
    val w = new Array[Int](64)
    for block <- 0 until padded / 64 do
      for t <- 0 until 16 do
        val o = block * 64 + t * 4
        w(t) = ((m(o) & 0xff) << 24) | ((m(o + 1) & 0xff) << 16) | ((m(o + 2) & 0xff) << 8) | (m(o + 3) & 0xff)
      for t <- 16 until 64 do
        val s0 = Integer.rotateRight(w(t - 15), 7) ^ Integer.rotateRight(w(t - 15), 18) ^ (w(t - 15) >>> 3)
        val s1 = Integer.rotateRight(w(t - 2), 17) ^ Integer.rotateRight(w(t - 2), 19) ^ (w(t - 2) >>> 10)
        w(t) = w(t - 16) + s0 + w(t - 7) + s1
      var Array(a, b, c, d, e, f, g, hh) = h.clone
      for t <- 0 until 64 do
        val t1 = hh + (Integer.rotateRight(e, 6) ^ Integer.rotateRight(e, 11) ^ Integer.rotateRight(e, 25)) +
          ((e & f) ^ (~e & g)) + k(t) + w(t)
        val t2 = (Integer.rotateRight(a, 2) ^ Integer.rotateRight(a, 13) ^ Integer.rotateRight(a, 22)) +
          ((a & b) ^ (a & c) ^ (b & c))
        hh = g; g = f; f = e; e = d + t1; d = c; c = b; b = a; a = t1 + t2
      h(0) += a; h(1) += b; h(2) += c; h(3) += d; h(4) += e; h(5) += f; h(6) += g; h(7) += hh
    h.flatMap(x => Array((x >>> 24).toByte, (x >>> 16).toByte, (x >>> 8).toByte, x.toByte))
