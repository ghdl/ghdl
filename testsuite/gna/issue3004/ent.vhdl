--  Instances and packages within blocks, at various depths.
entity ent is
  generic (g : natural);
end ent;

architecture behav of ent is
  package inst is new work.gen generic map (w => g);
  package plain is
    subtype vec_t is bit_vector (g - 1 downto 0);
    package sub is
      type rec_t is record
        v : vec_t;
        u : bit_vector (1 to g + 1);
      end record;
    end sub;
  end plain;

  signal sv : inst.vec_t;
  signal ss : inst.small_t;
  signal sr : inst.rec_t;
  signal sm : inst.mat_t;
  signal pv : plain.vec_t;
  signal pr : plain.sub.rec_t;
begin
  gen_loop : for i in 1 to 2 generate
    package ginst is new work.gen generic map (w => g + i);
    signal gr : ginst.rec_t;
    signal gm : ginst.mat_t;
    signal ov : inst.vec_t;
  begin
    gr.s <= i after 1 ns;
  end generate;

  blk : block
    package plain2 is
      type rec_t is record
        v : bit_vector (g + 9 downto g);
      end record;
    end plain2;
    signal br : plain2.rec_t;
    signal bv : plain.vec_t;
  begin
  end block;

  process
    package pinst is new work.gen generic map (w => g + 3);
    variable v : pinst.rec_t;
  begin
    v.v := (others => '1');
    ss <= 1;
    wait;
  end process;
end behav;
