library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

package pkg_conv03 is
  --  Matrix.
  type mat_t is array (0 to 1, 2 downto 0) of std_logic;
  type nat_mat_t is array (1 to 2, 0 to 1) of natural range 0 to 9;

  --  Only one element.
  subtype bv1_t is bit_vector (3 downto 3);
  type barr_t is array (0 to 0) of boolean;
  type marr_t is array (0 to 0, 1 downto 1) of bit;

  --  Not indexed by an integer.
  type color_t is (red, green, blue, 'x');
  type cvec_t is array (color_t) of std_logic;
  type carr_t is array (color_t range green to 'x') of unsigned (1 to 3);

  --  Not a standard integer.
  type my_int is range 3 downto -4;
  subtype my_nat is my_int range 0 to 1;

  --  0 is not a value.
  subtype pos_t is integer range 5 to 14;
  subtype neg_t is integer range -9 to -2;
  subtype col_t is color_t range blue to 'x';

  --  Only one value.
  type single_t is (one);
  subtype zero_t is integer range 0 to 0;

  --  Negative bounds.
  type sfix_t is array (integer range <>) of std_logic;
  type sfix_arr_t is array (0 to 1) of sfix_t (1 downto -2);

  --  One bit.
  type bit_rec_t is record
    b : bit;
    s : single_t;
  end record;
  type bit_rec_arr_t is array (0 to 1) of bit_rec_t;

  type rec_t is record
    m : mat_t;
    n : nat_mat_t;
    bv : bv1_t;
    b : barr_t;
    ma : marr_t;
    cv : cvec_t;
    ca : carr_t;
    mi : my_int;
    mn : my_nat;
    p : pos_t;
    ne : neg_t;
    c : col_t;
    cc : color_t range green to blue;
    s : single_t;
    z : zero_t;
    sf : sfix_t (0 downto -3);
    sa : sfix_arr_t;
    br : bit_rec_arr_t;
  end record;
end pkg_conv03;
