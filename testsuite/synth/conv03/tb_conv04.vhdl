library ieee;
use ieee.std_logic_1164.all;
use work.pkg_conv03.all;

entity tb_conv04 is
end tb_conv04;

architecture behav of tb_conv04 is
  signal in_mat, out_mat : nat_mat_t;
  signal in_bool, out_bool : barr_t;
  signal in_carr, out_carr : carr_t;
  signal in_neg, out_neg : neg_t;
  signal in_col, out_col : col_t;
  signal in_anon, out_anon : color_t range green to blue;
  signal in_zero, out_zero : zero_t;
  signal in_sfix, out_sfix : sfix_arr_t;
  signal in_br, out_br : bit_rec_arr_t;
begin
  dut : entity work.conv04
    port map (in_mat => in_mat, out_mat => out_mat,
              in_bool => in_bool, out_bool => out_bool,
              in_carr => in_carr, out_carr => out_carr,
              in_neg => in_neg, out_neg => out_neg,
              in_col => in_col, out_col => out_col,
              in_anon => in_anon, out_anon => out_anon,
              in_zero => in_zero, out_zero => out_zero,
              in_sfix => in_sfix, out_sfix => out_sfix,
              in_br => in_br, out_br => out_br);

  process
    procedure check is
    begin
      wait for 1 ns;
      assert out_mat = in_mat severity failure;
      assert out_bool = in_bool severity failure;
      assert out_carr = in_carr severity failure;
      assert out_neg = in_neg severity failure;
      assert out_col = in_col severity failure;
      assert out_anon = in_anon severity failure;
      assert out_zero = in_zero severity failure;
      assert out_sfix = in_sfix severity failure;
      assert out_br = in_br severity failure;
    end check;
  begin
    in_mat <= ((1, 2), (3, 9));
    in_bool <= (others => true);
    in_carr <= ("110", "011", "100");
    in_neg <= -9;
    in_col <= 'x';
    in_anon <= green;
    in_zero <= 0;
    in_sfix <= ("1000", "0110");
    in_br <= (('1', one), ('0', one));
    check;

    in_mat <= ((8, 7), (0, 5));
    in_bool <= (others => false);
    in_carr <= ("001", "101", "010");
    in_neg <= -2;
    in_col <= blue;
    in_anon <= blue;
    in_zero <= 0;
    in_sfix <= ("0001", "1011");
    in_br <= (('0', one), ('1', one));
    check;
    wait;
  end process;
end behav;
