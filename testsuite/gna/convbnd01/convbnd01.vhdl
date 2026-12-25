--  Conversions in associations of unconstrained ports.
package convbnd01_pkg is
  type rec is record
    a : integer;
    v : bit_vector;
  end record;
  type bva is array (natural range <>) of bit_vector;
end;

use work.convbnd01_pkg.all;
entity convbnd01_sub is
  port (ir : in rec; ic : in rec; ia : in bva; gr : in rec; ga : in bva;
        qr : out rec; qa : out bva; qc : out bva (open)(1 to 3));
end;

architecture behav of convbnd01_sub is
begin
  process
  begin
    qr <= (1, "101");
    qa <= ("101", "111");
    qc <= ("101", "111");
    wait for 2 ns;
    assert ic = (5, "001") severity failure;
    assert ir = (3, "110") and gr = (3, "110") severity failure;
    assert ia'length = 2 and ia (1) = "011" severity failure;
    assert ga'length = 2 and ga (0) = "100" severity failure;
    qr <= (2, "010");
    qa <= ("001", "110");
    qc <= ("001", "110");
    wait for 1 ns;
    assert qc (0) = "001" and qc (1) = "110" severity failure;
    assert qa (0) = "001" and qa (1) = "110" severity failure;
    wait;
  end process;
end behav;

use work.convbnd01_pkg.all;
entity convbnd01 is
end;

architecture behav of convbnd01 is
  subtype srec is rec (v (2 downto 0));
  subtype sbva is bva (0 to 1)(1 to 3);

  --  Not used by a signal.
  subtype frec is rec (v (2 downto 0));
  subtype crec is rec (v (2 downto 0));
  subtype fbva is bva (0 to 1)(1 to 3);

  function idf (r : rec) return frec is
  begin
    return r;
  end idf;

  function idf (a : bva) return fbva is
  begin
    return a;
  end idf;

  signal r, qr : srec := (1, "101");
  signal a, qa, qc : sbva := ("101", "111");
begin
  dut : entity work.convbnd01_sub
    port map (ir => srec (r), ic => crec'(5, "001"),
              ia => sbva (a), gr => idf (r), ga => idf (a),
              srec (qr) => qr, sbva (qa) => qa, sbva (qc) => qc);

  process
  begin
    wait for 1 ns;
    assert qr = srec'(1, "101") severity failure;
    assert qa = sbva'("101", "111") and qc = qa severity failure;
    r <= (3, "110");
    a <= ("100", "011");
    wait for 2 ns;
    assert qr = srec'(2, "010") severity failure;
    assert qa = sbva'("001", "110") and qc = qa severity failure;
    report "done";
    wait;
  end process;
end behav;
