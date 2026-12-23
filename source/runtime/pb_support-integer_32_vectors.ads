--  SPDX-FileCopyrightText: 2020-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: BSD-3-Clause
---------------------------------------------------------------------

with PB_Support.Vectors;
with Interfaces;

package PB_Support.Integer_32_Vectors is
  new PB_Support.Vectors (Interfaces.Integer_32);
pragma Preelaborate (PB_Support.Integer_32_Vectors);
