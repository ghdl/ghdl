library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity func1 is
  generic (w : positive := 5);
end func1;

architecture behav of func1 is
  type rec_t is record
    a : std_logic;
    b : unsigned(2 downto 0);
  end record;
  type state_t is (idle, run, stop);

  signal clk, clk2 : std_logic := '0';
  signal en : std_logic := '0';
  signal d : std_logic := '0';
  signal b : bit := '0';
  signal t : boolean := false;
  signal v : std_logic_vector(w - 1 downto 0) := (others => '0');
  signal bv : bit_vector(0 to 3) := "0000";
  signal n : natural range 0 to 15 := 0;
  signal r : rec_t := ('0', "000");
  signal s : state_t := idle;

  --  References.
  signal cnt, cnt2 : natural := 0;
  signal ok, ok3, ok2 : boolean := false;
  signal d_p, d_p2 : std_logic;
  signal b_p : bit;
  signal t_p : boolean;
  signal v_p, v_p2, v_p3 : std_logic_vector(w - 1 downto 0);
  signal n_p : natural;
  signal r_p : rec_t;
  signal s_p : state_t;
  signal d_c2 : std_logic;

  function ones (val : std_logic_vector) return natural is
    variable res : natural := 0;
  begin
    for i in val'range loop
      if val (i) = '1' then
        res := res + 1;
      end if;
    end loop;
    return res;
  end ones;
begin
  clk <= not clk after 5 ns when now < 10 us;
  clk2 <= not clk2 after 7 ns when now < 10 us;

  --  Pseudo random stimuli.
  process (clk)
    variable l : unsigned(22 downto 0) := (0 => '1', others => '0');
  begin
    if rising_edge (clk) then
      for i in 1 to 7 loop
        l := l (21 downto 0) & (l (22) xor l (17));
      end loop;
      en <= l (0);
      d <= l (1);
      b <= to_bit (l (2));
      t <= l (3) = '1';
      v <= std_logic_vector (l (w + 3 downto 4) and l (w + 9 downto 10));
      bv <= to_bitvector (std_logic_vector (l (9 downto 6)));
      n <= to_integer (l (3 downto 0));
      r <= (l (5), l (8 downto 6) and l (11 downto 9));
      s <= state_t'val (to_integer (l (13 downto 12)) mod 3);

      cnt <= cnt + 1;
      d_p <= d;
      d_p2 <= d_p;
      b_p <= b;
      t_p <= t;
      v_p <= v;
      v_p2 <= v_p;
      v_p3 <= v_p2;
      n_p <= n;
      r_p <= r;
      s_p <= s;
    end if;
  end process;

  process (clk2)
  begin
    if rising_edge (clk2) then
      cnt2 <= cnt2 + 1;
      d_c2 <= d;
    end if;
  end process;

  ok <= cnt >= 1;
  ok3 <= cnt >= 3;
  ok2 <= cnt2 >= 1;

  default clock is rising_edge (clk);

  prev1 : assert always (ok -> prev (d) = d_p);
  prev2 : assert always (ok3 -> prev (v, 3) = v_p3);
  prev3 : assert always (ok -> prev (n) = n_p);
  prev4 : assert always (ok -> prev (r) = r_p);
  prev5 : assert always (ok -> prev (s) = s_p);
  prev6 : assert always (ok -> prev (v (3 downto 1)) = v_p (3 downto 1));
  prev7 : assert always (ok -> prev (v (2)) = v_p (2));
  prev8 : assert always (ok -> prev (r.b) = r_p.b);
  prev9 : assert always (ok -> prev (n + 1) = n_p + 1);
  prev10 : assert always (ok -> prev (v & d) = v_p & d_p);
  prev11 : assert always (ok -> prev (v (n mod w)) = v_p (n_p mod w));
  prev12 : assert always (ok -> prev (ones (v)) = ones (v_p));
  prev13 : assert always (ok3 -> prev (prev (v)) = v_p2);
  prev14 : assert always (ok -> (prev (t) -> t_p));
  prev15 : assert always (ok -> (t_p -> prev (t)));

  stable1 : assert always (ok -> (stable (d) -> d = d_p));
  stable2 : assert always (ok -> (d = d_p -> stable (d)));
  stable3 : assert always (ok -> (stable (v) -> v = v_p));
  stable4 : assert always (ok -> (v = v_p -> stable (v)));
  stable5 : assert always (ok -> (stable (r) -> r = r_p));
  stable6 : assert always (ok -> (r = r_p -> stable (r)));
  stable7 : assert always (ok -> (s = s_p -> stable (s)));
  stable8 : assert always (ok -> (stable (s) -> s = s_p));

  rose1 : assert always (ok -> (rose (d) -> d = '1' and d_p = '0'));
  rose2 : assert always (ok -> (d = '1' and d_p = '0' -> rose (d)));
  rose3 : assert always (ok -> (rose (b) -> b = '1' and b_p = '0'));
  rose4 : assert always (ok -> (b = '1' and b_p = '0' -> rose (b)));
  rose5 : assert always (ok -> (rose (t) -> t and not t_p));
  rose6 : assert always (ok -> (t and not t_p -> rose (t)));
  fell1 : assert always (ok -> (fell (d) -> d = '0' and d_p = '1'));
  fell2 : assert always (ok -> (d = '0' and d_p = '1' -> fell (d)));
  fell3 : assert always (ok -> (not fell (v (0)) or v_p (0) = '1'));

  onehot1 : assert always (onehot (v) -> ones (v) = 1);
  onehot2 : assert always (ones (v) = 1 -> onehot (v));
  onehot3 : assert always (onehot0 (v) -> ones (v) <= 1);
  onehot4 : assert always (ones (v) <= 1 -> onehot0 (v));
  onehot5 : assert always (onehot (bv) -> ones (to_stdlogicvector (bv)) = 1);
  onehot6 : assert always (ones (to_stdlogicvector (bv)) = 1 -> onehot (bv));

  --  Another clock.
  clk2_1 : assert always (ok2 -> prev (d) = d_c2) @ rising_edge (clk2);

  --  In a sequence, with a next, and within an abort condition.
  seq1 : assert always {rose (d); fell (d)} |-> {d_p2 = '0' and d_p = '1'};
  next1 : assert always (rose (d) -> next (prev (d) = '1'));
  abort1 : assert (always (ok3 -> next_a[1 to 3] (prev (d) = d_p)))
    abort fell (d);

  cov1 : cover {rose (d); stable (d); fell (d)};

  gen : for i in 0 to w - 1 generate
    gen1 : assert always (ok -> prev (v (i)) = v_p (i));
    gen2 : assert always (ok -> (rose (v (i)) -> v_p (i) = '0'));
  end generate;

  blk : block
    signal d_b : std_logic;
  begin
    d_b <= d;
    blk1 : assert always (ok -> prev (d_b) = d_p);
  end block;
end behav;
