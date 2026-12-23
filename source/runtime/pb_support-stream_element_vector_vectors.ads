--  SPDX-FileCopyrightText: 2020-2026 Max Reznik <reznikmm@gmail.com>
--
--  SPDX-License-Identifier: BSD-3-Clause
---------------------------------------------------------------------

with PB_Support.Vectors;
with League.Stream_Element_Vectors;

package PB_Support.Stream_Element_Vector_Vectors is
  new PB_Support.Vectors (League.Stream_Element_Vectors.Stream_Element_Vector);
pragma Preelaborate (PB_Support.Stream_Element_Vector_Vectors);
