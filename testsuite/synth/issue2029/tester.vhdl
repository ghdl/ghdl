library ieee;
use ieee.std_logic_1164.all;

entity tester is
  generic (data_bits : natural := 0);
  port (clk_in       : in std_logic;
        a_reset_in   : in std_logic;
        wr_ready_out : in std_logic;
        wr_valid_in  : in std_logic;
        wr_data_in   : in std_logic_vector (data_bits - 1 downto 0));
end tester;

architecture formal of tester is
begin
  default clock is rising_edge(clk_in);

  assume always
    {not a_reset_in; wr_valid_in and not wr_ready_out} |=>
    {stable(wr_valid_in) and stable(wr_data_in)};
end formal;
