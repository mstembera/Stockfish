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

#ifndef GEOMETRY_H_INCLUDED
#define GEOMETRY_H_INCLUDED

#include <array>
#include <tuple>

#include "types.h"

namespace Stockfish {
namespace Geometry {

// Each ray starts with a knight jump followed by seven squares in distance order.
alignas(64) constexpr auto Permutations = [] {
    constexpr std::array<std::tuple<i8, i8>, 64> offsets{{
      {2, -1},  {1, 0},   {2, 0},   {3, 0},   {4, 0},   {5, 0},   {6, 0},   {7, 0},    // N
      {2, 1},   {1, 1},   {2, 2},   {3, 3},   {4, 4},   {5, 5},   {6, 6},   {7, 7},    // NE
      {1, 2},   {0, 1},   {0, 2},   {0, 3},   {0, 4},   {0, 5},   {0, 6},   {0, 7},    // E
      {-1, 2},  {-1, 1},  {-2, 2},  {-3, 3},  {-4, 4},  {-5, 5},  {-6, 6},  {-7, 7},   // SE
      {-2, 1},  {-1, 0},  {-2, 0},  {-3, 0},  {-4, 0},  {-5, 0},  {-6, 0},  {-7, 0},   // S
      {-2, -1}, {-1, -1}, {-2, -2}, {-3, -3}, {-4, -4}, {-5, -5}, {-6, -6}, {-7, -7},  // SW
      {-1, -2}, {0, -1},  {0, -2},  {0, -3},  {0, -4},  {0, -5},  {0, -6},  {0, -7},   // W
      {1, -2},  {1, -1},  {2, -2},  {3, -3},  {4, -4},  {5, -5},  {6, -6},  {7, -7},   // NW
    }};

    std::array<std::array<Square, SQUARE_NB>, SQUARE_NB> permutations{};
    for (Square focus = SQ_A1; focus <= SQ_H8; ++focus)
        for (int i = 0; i < 64; ++i)
        {
            const auto rank = static_cast<Rank>(rank_of(focus) + std::get<0>(offsets[i]));
            const auto file = static_cast<File>(file_of(focus) + std::get<1>(offsets[i]));
            permutations[focus][i] =
              (rank >= RANK_NB || file >= FILE_NB) ? SQ_NONE : make_square(file, rank);
        }
    return permutations;
}();

enum PieceBit : u8 {
    PBIT_WHITE_PAWN = 0b00000001,
    PBIT_BLACK_PAWN = 0b00000010,
    PBIT_PAWN       = 0b00000011,
    PBIT_KNIGHT     = 0b00000100,
    PBIT_BISHOP     = 0b00001000,
    PBIT_ROOK       = 0b00010000,
    PBIT_QUEEN      = 0b00100000,
    PBIT_KING       = 0b01000000,
    PBIT_NONE       = 0b10000000,
};

constexpr PieceBit operator|(PieceBit a, PieceBit b) {
    return static_cast<PieceBit>(static_cast<u8>(a) | static_cast<u8>(b));
}

alignas(16) constexpr auto PieceToPieceBit = [] {
    std::array<PieceBit, PIECE_NB> lut{};
    lut[W_PAWN]   = PBIT_WHITE_PAWN;
    lut[B_PAWN]   = PBIT_BLACK_PAWN;
    lut[W_KNIGHT] =
    lut[B_KNIGHT] = PBIT_KNIGHT;
    lut[W_BISHOP] =
    lut[B_BISHOP] = PBIT_BISHOP;
    lut[W_ROOK]   =
    lut[B_ROOK]   = PBIT_ROOK;
    lut[W_QUEEN]  =
    lut[B_QUEEN]  = PBIT_QUEEN;
    lut[W_KING]   =
    lut[B_KING]   = PBIT_KING;
    return lut;
}();

alignas(64) constexpr auto IncomingThreatsMask = [] {
    // PBIT_KING removed due to no king threats
    constexpr PieceBit ORTH      = PBIT_QUEEN | PBIT_ROOK;
    constexpr PieceBit DIAG      = PBIT_QUEEN | PBIT_BISHOP;
    constexpr PieceBit ORTH_NEAR = PBIT_QUEEN | PBIT_ROOK;
    constexpr PieceBit WHTE_PAWN = PBIT_QUEEN | PBIT_BISHOP | PBIT_WHITE_PAWN;
    constexpr PieceBit BLCK_PAWN = PBIT_QUEEN | PBIT_BISHOP | PBIT_BLACK_PAWN;

    return std::array<PieceBit, 64>{
      PBIT_KNIGHT, ORTH_NEAR, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // N
      PBIT_KNIGHT, BLCK_PAWN, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // NE
      PBIT_KNIGHT, ORTH_NEAR, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // E
      PBIT_KNIGHT, WHTE_PAWN, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // SE
      PBIT_KNIGHT, ORTH_NEAR, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // S
      PBIT_KNIGHT, WHTE_PAWN, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // SW
      PBIT_KNIGHT, ORTH_NEAR, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // W
      PBIT_KNIGHT, BLCK_PAWN, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // NW
    };
}();

constexpr auto OutgoingThreatsMask = [] {
    // Each byte holds distances 7 to 1, then the knight jump.
    std::array<u64, PIECE_NB> mask{};
    //                 NW       W        SW       S        SE       E        NE       N
    mask[W_PAWN]   = 0b00000010'00000000'00000000'00000000'00000000'00000000'00000010'00000000;
    mask[B_PAWN]   = 0b00000000'00000000'00000010'00000000'00000010'00000000'00000000'00000000;
    mask[W_KNIGHT] =
    mask[B_KNIGHT] = 0b00000001'00000001'00000001'00000001'00000001'00000001'00000001'00000001;
    mask[W_BISHOP] =
    mask[B_BISHOP] = 0b11111110'00000000'11111110'00000000'11111110'00000000'11111110'00000000;
    mask[W_ROOK]   =
    mask[B_ROOK]   = 0b00000000'11111110'00000000'11111110'00000000'11111110'00000000'11111110;
    mask[W_QUEEN]  =
    mask[B_QUEEN]  = 0b11111110'11111110'11111110'11111110'11111110'11111110'11111110'11111110;
    mask[W_KING]   =
    mask[B_KING]   = 0;  // excluded
    return mask;
}();

alignas(64) constexpr auto SliderMask = [] {
    // PBIT_KING removed due to no king threats
    constexpr PieceBit ORTH = PBIT_QUEEN | PBIT_ROOK;
    constexpr PieceBit DIAG = PBIT_QUEEN | PBIT_BISHOP;

    return std::array<PieceBit, 64>{
      PBIT_NONE, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // N
      PBIT_NONE, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // NE
      PBIT_NONE, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // E
      PBIT_NONE, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // SE
      PBIT_NONE, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // S
      PBIT_NONE, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // SW
      PBIT_NONE, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH, ORTH,  // W
      PBIT_NONE, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG, DIAG,  // NW
    };
}();

constexpr auto OutgoingInclusions = [] {
    // Indexed by attacker
    std::array<PieceBit, PIECE_NB> lut{};
    lut[W_PAWN]   =
    lut[B_PAWN]   = PBIT_KNIGHT | PBIT_ROOK;
    lut[W_KNIGHT] =
    lut[B_KNIGHT] = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_BISHOP] =
    lut[B_BISHOP] = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK;
    lut[W_ROOK]   =
    lut[B_ROOK]   = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK;
    lut[W_QUEEN]  =
    lut[B_QUEEN]  = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_KING]   =
    lut[B_KING]   = PBIT_NONE;
    return lut;
}();

constexpr auto IncomingInclusions = [] {
    // Indexed by victim
    std::array<PieceBit, PIECE_NB> lut{};
    lut[W_PAWN]   =
    lut[B_PAWN]   = PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_KNIGHT] =
    lut[B_KNIGHT] = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_BISHOP] =
    lut[B_BISHOP] = PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_ROOK]   =
    lut[B_ROOK]   = PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN;
    lut[W_QUEEN]  =
    lut[B_QUEEN]  = PBIT_KNIGHT | PBIT_QUEEN;
    lut[W_KING]   =
    lut[B_KING]   = PBIT_NONE;
    return lut;
}();

#ifdef USE_AVX512ICL

inline u64 find_victims(__m512i pbit, u64 closest) {
    // Skip the knight slot at the start of each ray.
    constexpr u64 mask = 0x0101010101010100ULL
                       * (PBIT_PAWN | PBIT_KNIGHT | PBIT_BISHOP | PBIT_ROOK | PBIT_QUEEN);
    return _mm512_test_epi8_mask(pbit, _mm512_set1_epi64(mask)) & closest;
}

inline u64 ray_flip(u64 br) { return (br << 32) | (br >> 32); }

inline u64 find_discoveries(u64 victims, u64 sliders) {
    // Intersect the per-ray presence bits before expanding them.
    constexpr u64 bias = 0x7E7E7E7E7E7E7E7EULL;
    const u64 rays = (victims + bias) & (sliders + bias) & 0x8080808080808080ULL;
    return rays - (rays >> 7);
}

inline __m512i rayspace_permutation_for(Square s) {
    return _mm512_loadu_epi8(Permutations[s].data());
}

inline __m512i permute_board(__m512i squares, __m512i board) {
    return _mm512_permutexvar_epi8(squares, board);
}

inline __m512i permute_board(__m512i squares, const std::array<Piece, SQUARE_NB>& board) {
    return permute_board(squares, _mm512_loadu_epi8(board.data()));
}

inline __m512i convert_pieces_to_pbit(__m512i squares, __m512i pieces) {
    const u64 valid = _mm512_cmpneq_epi8_mask(squares, _mm512_set1_epi8(SQ_NONE));
    return _mm512_maskz_shuffle_epi8(
      valid, _mm512_broadcast_i32x4(_mm_loadu_epi8(PieceToPieceBit.data())), pieces);
}

inline u64 find_closest(__m512i pbit) {
    // In each byte, bit 7 stops the borrow and bit 0 preserves the knight slot.
    const u64 occupied  = _mm512_test_epi8_mask(pbit, pbit);
    const u64 sentinels = occupied | 0x8181818181818181ULL;
    return occupied & ~(sentinels - 0x0303030303030303ULL);
}

inline u64 outgoing_threats(Piece pc, __m512i pbit, u64 closest) {
    return OutgoingThreatsMask[pc]
         & _mm512_test_epi8_mask(pbit, _mm512_set1_epi8(OutgoingInclusions[pc])) & closest;
}

inline u64 incoming_threats(Piece pc, __m512i pbit, u64 closest) {
    const __m512i mask = _mm512_and_si512(_mm512_loadu_epi8(IncomingThreatsMask.data()),
                                          _mm512_set1_epi8(IncomingInclusions[pc]));
    return _mm512_test_epi8_mask(pbit, mask) & closest;
}

inline u64 find_sliders(__m512i pbit, u64 closest) {
    return _mm512_test_epi8_mask(pbit, _mm512_loadu_epi8(SliderMask.data())) & closest;
}

#endif

}
}

#endif
