--  Instances within a package.
package pkginst is
  package i7 is new work.gen generic map (w => 7);
  package plain is
    constant c : natural := i7.w + 1;
    type rec_t is record
      v : bit_vector (1 to c);
    end record;
  end plain;
end pkginst;
