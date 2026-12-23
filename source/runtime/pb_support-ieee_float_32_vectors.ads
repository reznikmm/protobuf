--  SPDX-FileCopyrightText: 2020-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: BSD-3-Clause
---------------------------------------------------------------------

with Interfaces;
with PB_Support.Vectors;

package PB_Support.IEEE_Float_32_Vectors is
  new PB_Support.Vectors (Interfaces.IEEE_Float_32);

pragma Preelaborate (PB_Support.IEEE_Float_32_Vectors);
