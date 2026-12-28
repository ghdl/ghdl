library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

--  Multiplications of constants by std_logic_arith.
entity arithmul01 is
  port (us, su, ss, uu : out integer);
end arithmul01;

architecture behav of arithmul01 is
  --  Number of wrong products, for all the values and several lengths.
  function check (l_sign, r_sign : boolean) return natural is
    variable errs : natural := 0;
    variable l, r, e : integer;
  begin
    for ll in 1 to 5 loop
      for rl in 1 to 5 loop
        for i in 0 to 2**ll - 1 loop
          for j in 0 to 2**rl - 1 loop
            l := i;
            r := j;
            if l_sign and i >= 2**(ll - 1) then
              l := i - 2**ll;
            end if;
            if r_sign and j >= 2**(rl - 1) then
              r := j - 2**rl;
            end if;
            if l_sign and r_sign then
              e := conv_integer (signed'(conv_signed (l, ll)
                                         * conv_signed (r, rl)));
            elsif l_sign then
              e := conv_integer (signed'(conv_signed (l, ll)
                                         * conv_unsigned (r, rl)));
            elsif r_sign then
              e := conv_integer (signed'(conv_unsigned (l, ll)
                                         * conv_signed (r, rl)));
            else
              e := conv_integer (unsigned'(conv_unsigned (l, ll)
                                           * conv_unsigned (r, rl)));
            end if;
            if e /= l * r and not (l_sign and r_sign and ll = 1 and rl = 1)
            then
              errs := errs + 1;
            end if;
          end loop;
        end loop;
      end loop;
    end loop;
    return errs;
  end check;

  constant c_us : natural := check (false, true);
  constant c_su : natural := check (true, false);
  constant c_ss : natural := check (true, true);
  constant c_uu : natural := check (false, false);
begin
  assert c_us = 0 report "unsigned * signed" severity failure;
  assert c_su = 0 report "signed * unsigned" severity failure;
  assert c_ss = 0 report "signed * signed" severity failure;
  assert c_uu = 0 report "unsigned * unsigned" severity failure;

  us <= c_us;
  su <= c_su;
  ss <= c_ss;
  uu <= c_uu;
end behav;
