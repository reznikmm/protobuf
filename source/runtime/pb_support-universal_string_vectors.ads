--  SPDX-FileCopyrightText: 2020-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: BSD-3-Clause
---------------------------------------------------------------------

with PB_Support.Vectors;
with League.Strings;

package PB_Support.Universal_String_Vectors is
  new PB_Support.Vectors (League.Strings.Universal_String);
pragma Preelaborate (PB_Support.Universal_String_Vectors);
