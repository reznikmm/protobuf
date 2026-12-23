--  SPDX-FileCopyrightText: 2020-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: BSD-3-Clause
---------------------------------------------------------------------

with PB_Support.Vectors;
with Interfaces;

package PB_Support.Unsigned_64_Vectors is
  new PB_Support.Vectors (Interfaces.Unsigned_64);
pragma Preelaborate (PB_Support.Unsigned_64_Vectors);
