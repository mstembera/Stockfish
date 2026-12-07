/*
  Stockfish, a UCI chess playing engine derived from Glaurung 2.1
  Copyright (C) 2004-2026 The Stockfish developers (see AUTHORS file)

  Stockfish is free software: you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation, either version 3 of the License, or
  (at your option) any later version.

  Stockfish is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details.

  You should have received a copy of the GNU General Public License
  along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

#include "movegen.h"

#include <algorithm>
#include <cassert>
#include <initializer_list>
#include <type_traits>

#include "attacks.h"
#include "bitboard.h"
#include "position.h"

#if defined(USE_AVX512ICL)
    #include <immintrin.h>
#endif

namespace Stockfish {

namespace {

#if defined(USE_AVX512ICL)

template<Direction offset>
inline Move* splat_pawn_moves(Move* moveList, Bitboard to_bb) {
    assert(popcount(to_bb) <= 8);  // <= 8 pawns per side

    const __m128i toSquares =
      _mm_cvtepi8_epi16(_mm512_castsi512_si128(_mm512_maskz_compress_epi8(to_bb, AllSquares)));
    const __m128i fromSquares = _mm_subs_epi16(toSquares, _mm_set1_epi16(offset));
    const __m128i moves       = _mm_or_si128(_mm_slli_epi16(fromSquares, Move::FromSqShift),
                                             _mm_slli_epi16(toSquares, Move::ToSqShift));

    _mm_storeu_si128(reinterpret_cast<__m128i*>(moveList), moves);
    return moveList + popcount(to_bb);
}

inline Move* splat_moves(Move* moveList, Square from, Bitboard to_bb) {
    assert(popcount(to_bb) <= 32);  // Q can attack up to 27 squares

    const __m512i fromVec = _mm512_set1_epi16(Move(from, SQUARE_ZERO).raw());
    const __m512i toSquares =
      _mm512_cvtepi8_epi16(_mm512_castsi512_si256(_mm512_maskz_compress_epi8(to_bb, AllSquares)));
    const __m512i moves = _mm512_or_si512(fromVec, _mm512_slli_epi16(toSquares, Move::ToSqShift));

    _mm512_storeu_si512(moveList, moves);
    return moveList + popcount(to_bb);
}

#else

template<Direction offset>
inline Move* splat_pawn_moves(Move* moveList, Bitboard to_bb) {
    while (to_bb)
    {
        Square to   = pop_lsb(to_bb);
        *moveList++ = Move(to - offset, to);
    }
    return moveList;
}

inline Move* splat_moves(Move* moveList, Square from, Bitboard to_bb) {
    while (to_bb)
        *moveList++ = Move(from, pop_lsb(to_bb));
    return moveList;
}

#endif

template<Direction>
inline int splat_pawn_moves(int remaining, Bitboard to_bb) {
    return remaining - popcount(to_bb);
}

inline int splat_moves(int remaining, Square, Bitboard to_bb) {
    return remaining - popcount(to_bb);
}

template<GenType Type, Direction D, bool Enemy>
Move* make_promotions(Move* moveList, [[maybe_unused]] Square to) {

    constexpr bool          all  = Type == EVASIONS;
    [[maybe_unused]] Square from = to - D;

    if constexpr (Type == CAPTURES || all)
        *moveList++ = Move::make<PROMOTION>(from, to, QUEEN);

    if constexpr ((Type == CAPTURES && Enemy) || (Type == QUIETS && !Enemy) || all)
    {
        *moveList++ = Move::make<PROMOTION>(from, to, ROOK);
        *moveList++ = Move::make<PROMOTION>(from, to, BISHOP);
        *moveList++ = Move::make<PROMOTION>(from, to, KNIGHT);
    }

    return moveList;
}


// remaining is the move budget when counting, or the write pointer when generating.
template<Color Us, GenType Type, typename Output>
Output generate_pawn_moves(const Position& pos, Output remaining, Bitboard target) {

    static_assert((Type == ALL) == std::is_same_v<Output, int>,
                  "Unsupported output type in generate_pawn_moves()");

    constexpr Color     Them     = ~Us;
    constexpr Bitboard  TRank7BB = (Us == WHITE ? Rank7BB : Rank2BB);
    constexpr Bitboard  TRank3BB = (Us == WHITE ? Rank3BB : Rank6BB);
    constexpr Direction Up       = pawn_push(Us);
    constexpr Direction UpRight  = (Us == WHITE ? NORTH_EAST : SOUTH_WEST);
    constexpr Direction UpLeft   = (Us == WHITE ? NORTH_WEST : SOUTH_EAST);

    const Bitboard emptySquares = ~pos.pieces();
    const Bitboard pinned       = pos.blockers_for_king(Us);
    const Square   ksq          = pos.square<KING>(Us);

    const Bitboard pawnsNotOn7 = pos.pieces(Us, PAWN) & ~TRank7BB;
    const Bitboard pushable    = ~pinned | file_bb(ksq);

    // Single and double pawn pushes, no promotions
    if constexpr (Type != CAPTURES)
    {
        Bitboard b1 = shift(pawnsNotOn7 & pushable, Up) & emptySquares;
        Bitboard b2 = shift(b1 & TRank3BB, Up) & emptySquares;

        if constexpr (Type == EVASIONS)  // Consider only blocking squares
        {
            b1 &= target;
            b2 &= target;
        }

        if constexpr (Type == ALL)
        {
            remaining -= popcount(b1 | b2);  // b1 and b2 are disjoint
            if (remaining <= 0)
                return remaining;
        }
        else
        {
            remaining = splat_pawn_moves<Up>(remaining, b1);
            remaining = splat_pawn_moves<Up + Up>(remaining, b2);
        }
    }

    const Bitboard enemies         = Type == EVASIONS ? pos.checkers() : pos.pieces(Them);
    const Bitboard pawnsOn7        = pos.pieces(Us, PAWN) & TRank7BB;
    const Bitboard canCaptureLeft  = ~pinned | Attacks::antidiag_mask_bb(ksq);
    const Bitboard canCaptureRight = ~pinned | Attacks::diag_mask_bb(ksq);

    // Promotions and underpromotions
    if (pawnsOn7)
    {
        Bitboard b1 = shift(pawnsOn7 & canCaptureRight, UpRight) & enemies;
        Bitboard b2 = shift(pawnsOn7 & canCaptureLeft, UpLeft) & enemies;
        Bitboard b3 = shift(pawnsOn7 & pushable, Up) & emptySquares;

        if constexpr (Type == EVASIONS)
            b3 &= target;

        if constexpr (Type == ALL)
        {
            remaining -= 4 * (popcount(b1) + popcount(b2) + popcount(b3));
            if (remaining <= 0)
                return remaining;
        }
        else
        {
            while (b1)
                remaining = make_promotions<Type, UpRight, true>(remaining, pop_lsb(b1));

            while (b2)
                remaining = make_promotions<Type, UpLeft, true>(remaining, pop_lsb(b2));

            while (b3)
                remaining = make_promotions<Type, Up, false>(remaining, pop_lsb(b3));
        }
    }

    // Standard and en passant captures
    if constexpr (Type != QUIETS)
    {
        Bitboard b1 = shift(pawnsNotOn7 & canCaptureRight, UpRight) & enemies;
        Bitboard b2 = shift(pawnsNotOn7 & canCaptureLeft, UpLeft) & enemies;

        remaining = splat_pawn_moves<UpRight>(remaining, b1);
        remaining = splat_pawn_moves<UpLeft>(remaining, b2);

        const Square epSq = pos.ep_square();

        if (epSq != SQ_NONE)
        {
            assert(rank_of(epSq) == relative_rank(Us, RANK_6));

            b1 = pawnsNotOn7
               & ((canCaptureRight & shift(square_bb(epSq), -UpRight))
                  | (canCaptureLeft & shift(square_bb(epSq), -UpLeft)));
            assert(b1);

            if constexpr (Type == ALL)
                remaining -= popcount(b1);
            else
            {
                while (b1)
                    *remaining++ = Move::make<EN_PASSANT>(pop_lsb(b1), epSq);
            }
        }
    }

    return remaining;
}


template<PieceType Pt, typename Output>
Output generate_moves(const Position& pos, Output output, Bitboard target, Color us) {

    static_assert(Pt != KING && Pt != PAWN, "Unsupported piece type in generate_moves()");

    const Square   ksq    = pos.square<KING>(us);
    const Bitboard pinned = pos.blockers_for_king(us);

    Bitboard bb = pos.pieces(us, Pt) & ~pinned;
    while (bb)
    {
        Square   from = pop_lsb(bb);
        Bitboard b    = Attacks::attacks_bb(Pt, from, pos.pieces()) & target;

        output = splat_moves(output, from, b);
        if constexpr (std::is_same_v<Output, int>)
            if (output <= 0)
                return output;
    }

    if constexpr (Pt != KNIGHT)  // pinned knights cannot move
    {
        bb = pos.pieces(us, Pt) & pinned;
        while (bb)
        {
            Square   from = pop_lsb(bb);
            Bitboard b    = Attacks::attacks_bb(Pt, from, pos.pieces()) & target;
            b &= Attacks::line_bb(ksq, from);

            output = splat_moves(output, from, b);
            if constexpr (std::is_same_v<Output, int>)
                if (output <= 0)
                    return output;
        }
    }

    return output;
}

template<bool Castling, typename Output>
Output generate_king_moves(const Position& pos, Output output, Bitboard target, Color us) {
    const Square ksq = pos.square<KING>(us);
    Bitboard     b   = Attacks::attacks_bb(KING, ksq) & target;
    if (b)
        output = splat_moves(output, ksq, b & ~pos.threats_by(ALL_PIECES));

    if constexpr (Castling)
    {
        if constexpr (std::is_same_v<Output, int>)
            if (output <= 0)
                return output;

        if (pos.can_castle(us & ANY_CASTLING))
        {
            for (CastlingRights cr : {us & KING_SIDE, us & QUEEN_SIDE})
            {
                if (!pos.can_castle(cr) || pos.castling_impeded(cr))
                    continue;

                Square rookSquare = pos.castling_rook_square(cr);
                Square to         = relative_square(us, rookSquare > ksq ? SQ_G1 : SQ_C1);

                if (!(Attacks::between_bb(ksq, to) & pos.threats_by(ALL_PIECES))
                    && !(pos.blockers_for_king(us) & rookSquare))
                {
                    if constexpr (std::is_same_v<Output, int>)
                        --output;
                    else
                        *output++ = Move::make<CASTLING>(ksq, rookSquare);
                }
            }
        }
    }

    return output;
}

}  // namespace


// <CAPTURES>     Generates all legal captures plus queen promotions
// <QUIETS>       Generates all legal non-captures and underpromotions
// <EVASIONS>     Generates all legal check evasions
//
// Returns a pointer to the end of the move list.
template<GenType Type>
Move* generate(const Position& pos, Move* moveList) {

    static_assert(Type != ALL, "Unsupported type in generate()");
    assert((Type == EVASIONS) == bool(pos.checkers()));

    const Color  us  = pos.side_to_move();
    const Square ksq = pos.square<KING>(us);
    Bitboard     target;

    // Skip generating non-king moves when in double check
    if (Type != EVASIONS || !more_than_one(pos.checkers()))
    {
        target = Type == EVASIONS ? Attacks::between_bb(ksq, lsb(pos.checkers()))
               : Type == CAPTURES ? pos.pieces(~us)
                                  : ~pos.pieces();  // QUIETS

        moveList = us == WHITE ? generate_pawn_moves<WHITE, Type>(pos, moveList, target)
                               : generate_pawn_moves<BLACK, Type>(pos, moveList, target);
        moveList = generate_moves<KNIGHT>(pos, moveList, target, us);
        moveList = generate_moves<BISHOP>(pos, moveList, target, us);
        moveList = generate_moves<ROOK>(pos, moveList, target, us);
        moveList = generate_moves<QUEEN>(pos, moveList, target, us);
    }

    if constexpr (Type == EVASIONS)
        target = ~pos.pieces(us);

    return generate_king_moves<Type == QUIETS>(pos, moveList, target, us);
}

// Explicit template instantiations
template Move* generate<CAPTURES>(const Position&, Move*);
template Move* generate<QUIETS>(const Position&, Move*);
template Move* generate<EVASIONS>(const Position&, Move*);

// generate<ALL> generates all the legal moves in the given position

template<>
Move* generate<ALL>(const Position& pos, Move* moveList) {
    return pos.checkers() ? generate<EVASIONS>(pos, moveList)
                          : generate<QUIETS>(pos, generate<CAPTURES>(pos, moveList));
}

int count_legal_moves(const Position& pos, int limit) {
    assert(!pos.checkers() && limit > 0);

    const Color    us        = pos.side_to_move();
    const Bitboard target    = ~pos.pieces(us);
    int            remaining = us == WHITE ? generate_pawn_moves<WHITE, ALL>(pos, limit, target)
                                           : generate_pawn_moves<BLACK, ALL>(pos, limit, target);
    if (remaining > 0)
        remaining = generate_moves<QUEEN>(pos, remaining, target, us);
    if (remaining > 0)
        remaining = generate_moves<ROOK>(pos, remaining, target, us);
    if (remaining > 0)
        remaining = generate_moves<BISHOP>(pos, remaining, target, us);
    if (remaining > 0)
        remaining = generate_moves<KNIGHT>(pos, remaining, target, us);
    if (remaining > 0)
        remaining = generate_king_moves<true>(pos, remaining, target, us);

    return limit - std::max(remaining, 0);
}

}  // namespace Stockfish
