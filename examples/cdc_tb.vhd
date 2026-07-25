-- cdc_tb.vhd — two-clock functional test of the generated CDC synchronisers.
-- Fast = 10 ns, Slow = 40 ns (4:1).  Issues 3 one-fast-cycle input pulses and a
-- level change; checks the slow domain sees a level of 1 and EXACTLY 3 pulses.
library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity cdc_tb is
end entity cdc_tb;

architecture sim of cdc_tb is
    signal clk_fast : std_logic := '0';
    signal clk_slow : std_logic := '0';
    signal rst_fast : std_logic := '1';
    signal rst_slow : std_logic := '1';
    signal lvl_in   : std_logic := '0';
    signal pulse_in : std_logic := '0';
    signal lvl_out  : std_logic;
    signal pulse_out: std_logic;

    signal word_in    : unsigned(7 downto 0) := (others => '0');
    signal word_en    : std_logic := '0';
    signal word_out   : unsigned(7 downto 0);
    signal word_valid : std_logic;
    signal word_ready : std_logic;

    signal pulses_seen : integer := 0;
    signal prev_pout   : std_logic := '0';
    signal words_seen  : integer := 0;
    signal last_word   : unsigned(7 downto 0) := (others => '0');
begin
    dut : entity work.cdc port map (
        clk_fast => clk_fast, clk_slow => clk_slow,
        rst_fast => rst_fast, rst_slow => rst_slow,
        lvl_in => lvl_in, pulse_in => pulse_in,
        lvl_out => lvl_out, pulse_out => pulse_out,
        word_in => word_in, word_en => word_en,
        word_out => word_out, word_valid => word_valid, word_ready => word_ready );

    clk_fast <= not clk_fast after 5 ns;    -- 10 ns period
    clk_slow <= not clk_slow after 20 ns;   -- 40 ns period

    -- Count rising edges of pulse_out, sampled in the slow domain.
    process (clk_slow)
    begin
        if rising_edge(clk_slow) then
            if pulse_out = '1' and prev_pout = '0' then
                pulses_seen <= pulses_seen + 1;
            end if;
            prev_pout <= pulse_out;
            -- Latch each word the handshake delivers (valid pulse) in the slow domain.
            if word_valid = '1' then
                words_seen <= words_seen + 1;
                last_word  <= word_out;
            end if;
        end if;
    end process;

    -- Stimulus, driven in the fast domain.
    process
        procedure fast_pulse is
        begin
            wait until rising_edge(clk_fast);
            pulse_in <= '1';
            wait until rising_edge(clk_fast);
            pulse_in <= '0';
        end procedure;
    begin
        rst_fast <= '1'; rst_slow <= '1';
        wait for 60 ns;
        rst_fast <= '0'; rst_slow <= '0';
        wait for 60 ns;

        lvl_in <= '1';                       -- level crossing

        fast_pulse; wait for 120 ns;         -- 3 spaced pulses
        fast_pulse; wait for 120 ns;
        fast_pulse; wait for 200 ns;

        -- Hand a word (0xA5) across when the handshake is ready.
        word_in <= x"A5";
        wait until rising_edge(clk_fast) and word_ready = '1';
        word_en <= '1';
        wait until rising_edge(clk_fast);
        word_en <= '0';
        wait for 400 ns;                     -- let the 4-phase handshake complete

        assert lvl_out = '1'
            report "FAIL: lvl_out did not follow lvl_in across the crossing"
            severity error;
        assert pulses_seen = 3
            report "FAIL: pulse count = " & integer'image(pulses_seen) & ", expected 3"
            severity error;
        assert words_seen = 1
            report "FAIL: word count = " & integer'image(words_seen) & ", expected 1"
            severity error;
        assert last_word = x"A5"
            report "FAIL: word_out = " & integer'image(to_integer(last_word)) & ", expected 165"
            severity error;
        report "cdc ok: lvl_out=1  pulses_seen=" & integer'image(pulses_seen)
             & "  words_seen=" & integer'image(words_seen)
             & "  last_word=0x" & integer'image(to_integer(last_word));
        std.env.stop;
    end process;
end architecture sim;
