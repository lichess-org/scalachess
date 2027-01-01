package chess
package mateless

import scala.annotation.tailrec

/** Mateless's lock detector: pawns, kings and bishops form a structure that no series of legal
  * moves can open, so the flagged side can never be mated (FIDE 5.2.2, 6.9).
  *
  * It reads the bitboards only and searches nothing. Walls (pawns the other side can never take),
  * the pawns they block, the kings' reaches and the squares where a side may take a pawn grow into
  * each other up to a fixed point. The structure leaks if a pawn can promote or capture, a bishop
  * can reach a pawn's path, or the flagged king can be caught where it has no sure flight. A knight,
  * rook or queen, two bishops of one side on one colour or an en passant square fails it at once.
  * Sound, not complete. Step by step: https://cuneytinann.github.io/Mateless/#lock
  */
object Lock:

  private inline val FileA = 0x0101010101010101L
  private inline val FileH = 0x8080808080808080L
  private inline val Rank1 = 0xffL
  private inline val Rank8 = 0xff00000000000000L
  private inline val Dark = 0xaa55aa55aa55aa55L

  private inline def north(w: Long): Long = w << 8
  private inline def south(w: Long): Long = w >>> 8
  private inline def sideways(w: Long): Long = ((w << 1) & ~FileA) | ((w >>> 1) & ~FileH)
  private inline def zone(w: Long): Long =
    val v = w | (w << 8) | (w >>> 8)
    v | sideways(v)
  private inline def diagonal(w: Long): Long = sideways((w << 8) | (w >>> 8))
  private inline def count(w: Long): Int = java.lang.Long.bitCount(w)

  /** Every square reachable from g by steps north (south) through squares of p. */
  private inline def fillNorth(g: Long, p: Long): Long =
    val g1 = g | (p & (g << 8))
    val p1 = p & (p << 8)
    val g2 = g1 | (p1 & (g1 << 16))
    val p2 = p1 & (p1 << 16)
    g2 | (p2 & (g2 << 32))
  private inline def fillSouth(g: Long, p: Long): Long =
    val g1 = g | (p & (g >>> 8))
    val p1 = p & (p >>> 8)
    val g2 = g1 | (p1 & (g1 >>> 16))
    val p2 = p1 & (p1 >>> 16)
    g2 | (p2 & (g2 >>> 32))

  /** Every square a king may reach from k, one step at a time through squares of m. */
  @tailrec private def kingReach(k: Long, m: Long): Long =
    val a = k | (zone(k) & m)
    if a == k then k else kingReach(a, m)

  /** Every square a bishop may reach from b, one diagonal step at a time through squares of m. */
  @tailrec private def bishopReach(b: Long, m: Long): Long =
    val a = b | (diagonal(b) & m)
    if a == b then b else bishopReach(a, m)

  private inline def twinBishops(b: Long): Boolean = count(b & Dark) > 1 || count(b & ~Dark) > 1

  /** Can `flagged` never be mated, by the lock detector? */
  def cannotBeMated(pos: Position, flagged: Color): Boolean =
    val b = pos.board
    if (b.knights.value | b.rooks.value | b.queens.value) != 0 then false
    else
      val wb = (b.bishops & b.white).value
      val bb = (b.bishops & b.black).value
      !twinBishops(wb) && !twinBishops(bb) && pos.enPassantSquare.isEmpty &&
      !leaks(
        (b.pawns & b.white).value,
        (b.pawns & b.black).value,
        (b.kings & b.white).value,
        (b.kings & b.black).value,
        wb,
        bb,
        flagged
      )

  /** Does the structure leak to the flagged king? */
  private def leaks(wp: Long, bp: Long, wk: Long, bk: Long, wb: Long, bb: Long, flagged: Color): Boolean =

    // The cycle: walls -> pawns that can never move -> king reaches -> capture squares -> walls.
    // pw, pb: the walls of the pass before (-1 before the first).
    @tailrec def cycle(
        pw: Long,
        pb: Long,
        wFixed: Long,
        bFixed: Long,
        wKing: Long,
        bKing: Long,
        wTake: Long,
        bTake: Long
    ): Boolean =
      val wWall = wp & ~bTake
      val bWall = bp & ~wTake
      val nwFixed = wFixed & wWall & south(bWall | wFixed)
      val nbFixed = bFixed & bWall & north(wWall | bFixed)
      if wWall == pw && bWall == pb && nwFixed == wFixed && nbFixed == bFixed then
        settled(wWall, bWall, wFixed, bFixed, wKing, bKing)
      else
        val nwKing = kingReach(wKing, ~(nwFixed | sideways(south(nbFixed))))
        val nbKing = kingReach(bKing, ~(nbFixed | sideways(north(nwFixed))))
        val tb = bTake | nbKing
        val nbTake = tb | south(fillSouth(tb & ~bWall, ~bWall))
        val tw = wTake | nwKing
        val nwTake = tw | north(fillNorth(tw & ~wWall, ~wWall))
        if nwFixed == wFixed && nbFixed == bFixed && nwKing == wKing && nbKing == bKing &&
          nbTake == bTake && nwTake == wTake
        then settled(wWall, bWall, wFixed, bFixed, wKing, bKing)
        else cycle(wWall, bWall, nwFixed, nbFixed, nwKing, nbKing, nwTake, nbTake)

    // At the fixed point: the pawns' cones (the squares they may still reach), then the bishops' reaches.
    def settled(wWall: Long, bWall: Long, wFixed: Long, bFixed: Long, wKing: Long, bKing: Long): Boolean =
      val wCone = fillNorth(wp, ~bWall)
      val bCone = fillSouth(bp, ~wWall)
      ((wCone & Rank8) | (bCone & Rank1)) != 0 || // a pawn can promote
      (north(sideways(wCone)) & bCone) != 0 || { // a pawn can capture
        val m = ~(wFixed | bFixed)
        val wBish = bishopReach(wb, m)
        val bBish = bishopReach(bb, m)
        (diagonal(wBish) & bCone) != 0 || (diagonal(bBish) & wCone) != 0 || // a bishop meets a pawn's path
        netLeaks(wCone, bCone, wKing, bKing, wBish, bBish, flagged)
      }

    // Quick reject with the first walls (the capture squares are only the kings' squares yet).
    val wc0 = fillNorth(wp, ~(bp & ~wk))
    val bc0 = fillSouth(bp, ~(wp & ~bk))
    ((wc0 & Rank8) | (bc0 & Rank1)) != 0 || (north(sideways(wc0)) & bc0) != 0 ||
    cycle(-1L, -1L, wp, bp, wk, bk, wk, bk)

  /** The mating net: can the flagged king be caught by the other side's pawns and bishops? */
  private def netLeaks(
      wCone: Long,
      bCone: Long,
      wKing: Long,
      bKing: Long,
      wBish: Long,
      bBish: Long,
      flagged: Color
  ): Boolean =
    val attack =
      if flagged.white then diagonal(bBish) | sideways(south(bCone))
      else diagonal(wBish) | sideways(north(wCone))
    val reach = if flagged.white then wKing else bKing
    val free =
      if flagged.white then ~(wCone | zone(bKing) | attack) else ~(bCone | zone(wKing) | attack)
    val spare = free & ~(if flagged.white then wBish else bBish)
    val flight =
      sideways(spare) | north(spare) | south(spare) | ((north(free) | south(free)) & sideways(free))
    (attack & reach & ~flight) != 0
