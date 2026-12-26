// Chisel wrapper for the SystemVerilog PLRU victim selector:
//   SvPLRUSelectTreeExplicit.sv -> state -> victim way (combinational)
//
// It follows the xs-utils "Sv*" integration pattern (see SvPriorityEncoder.scala):
//   object  ..Impl extends VlogModule   : parameterized SV template
//   class   ..Impl extends VlogExtModule: flat Chisel ports + SV parameter + registration
//   class   ..     extends RawModule    : typed inline wrapper
//   object  ..                         : apply factories with input checks
package xs.utils.verilog

import chisel3._
import chisel3.experimental.{SourceInfo, inlineInstance, requireIsHardware}
import chisel3.util.log2Ceil

/** Tree-PLRU victim selector (source: sv_plru/SvPLRUSelectTreeExplicit.sv).
  * The state bit layout matches the rocket-chip PseudoLRU tree, so a state read from an
  * existing `ReplacementPolicy` PLRU array can be fed in directly.
  */
class SvPLRUSelectTreeExplicitImpl(ways: Int = 4)
    extends VlogExtModule(Map("WAYS" -> ways)) {
  require(ways > 1 && (ways & (ways - 1)) == 0,
    s"SvPLRUSelectTreeExplicit WAYS must be a power of two greater than one, got $ways")

  val io = IO(new Bundle {
    val select_state = Input(UInt((ways - 1).W))
    val victim_way   = Output(UInt(math.max(1, log2Ceil(ways)).W))
  })

  private val rtl = new VlogRegistry
  override val desiredName: String = rtl.nameOf(SvPLRUSelectTreeExplicitImpl)
  rtl.register(this, SvPLRUSelectTreeExplicitImpl)
}

object SvPLRUSelectTreeExplicitImpl extends VlogModule {
  override val moduleName = "SvPLRUSelectTreeExplicit"

  override def render(ctx: VlogContext): String =
    s"""// VCS coverage exclude_file
       |module ${ctx.selfName} #(
       |  parameter integer WAYS = 4
       |) (
       |  input  wire [WAYS - 2:0]                            io_select_state,
       |  output wire [((WAYS > 1) ? $$clog2(WAYS) : 1) - 1:0] io_victim_way
       |);
       |  localparam integer WAY_BITS = (WAYS > 1) ? $$clog2(WAYS) : 1;
       |
       |  // Map (level, prefix) to the rocket-chip PLRU state-bit index. All callers pass
       |  // generate-time constants, so this is evaluated entirely at elaboration time.
       |  function automatic integer plru_node_pos(input integer level, input integer prefix);
       |    integer pos_stage  [WAY_BITS];
       |    integer span_stage [WAY_BITS];
       |    begin
       |      pos_stage[0]  = WAYS - 2;
       |      span_stage[0] = WAYS;
       |      for (integer j = 0; j < level; j++) begin
       |        if (((prefix >> (level - 1 - j)) & 1) != 0) begin
       |          pos_stage[j + 1] = pos_stage[j] - 1;
       |        end else begin
       |          pos_stage[j + 1] = pos_stage[j] - span_stage[j] / 2;
       |        end
       |        span_stage[j + 1] = span_stage[j] / 2;
       |      end
       |      plru_node_pos = pos_stage[level];
       |    end
       |  endfunction
       |
       |  if (WAYS < 2 || (WAYS & (WAYS - 1)) != 0) begin : gen_invalid_ways
       |    $$error("SvPLRUSelectTreeExplicit: WAYS must be a power of two greater than one");
       |  end else if (WAY_BITS == 1) begin : gen_single_decision
       |    // WAYS == 2: the root's only decision is the victim way itself.
       |    assign io_victim_way = io_select_state[0];
       |  end else begin : gen_valid_ways
       |    // Track dependencies per tree node to avoid a false UNOPTFLAT cycle across the two arrays.
       |    wire [WAY_BITS - 1:0] path       [0:WAYS - 2] /* verilator split_var */;
       |    wire [WAY_BITS - 2:0] child_path [0:WAYS - 2] /* verilator split_var */;
       |
       |    // height 0 = nodes directly above the leaves, height WAY_BITS-1 = root.
       |    // Every node is driven once; continuous assignments resolve bottom-up.
       |    for (genvar height = 0; height < WAY_BITS; height++) begin : gen_height
       |      for (genvar i = 0; i < (1 << (WAY_BITS - 1 - height)); i++) begin : gen_node
       |        localparam integer POS = plru_node_pos(WAY_BITS - 1 - height, i);
       |
       |        if (height == 0) begin : gen_leaf_parent
       |          assign child_path[POS] = '0;
       |          assign path[POS] = {io_select_state[POS], child_path[POS]};
       |        end else begin : gen_inner_node
       |          assign child_path[POS] = io_select_state[POS] ? path[POS - 1][WAY_BITS - 1:1]
       |                                                          : path[POS - (1 << height)][WAY_BITS - 1:1];
       |          assign path[POS] = {io_select_state[POS], child_path[POS]};
       |        end
       |      end
       |    end
       |
       |    assign io_victim_way = path[WAYS - 2];
       |  end
       |endmodule
       |""".stripMargin
}

/** Inline wrapper for the combinational victim selector. */
class SvPLRUSelectTreeExplicit(ways: Int = 4) extends RawModule {
  require(ways > 1 && (ways & (ways - 1)) == 0,
    s"SvPLRUSelectTreeExplicit requires power-of-two ways greater than one, got $ways")

  val io = IO(new Bundle {
    val state     = Input(UInt((ways - 1).W))
    val victimWay = Output(UInt(math.max(1, log2Ceil(ways)).W))
  })

  private val core = Module(new SvPLRUSelectTreeExplicitImpl(ways))
  core.io.select_state := io.state
  io.victimWay := core.io.victim_way
  inlineInstance(this)
}

object SvPLRUSelectTreeExplicit {
  /** Victim way for `state`; the way count is inferred from the state width (ways = state width + 1). */
  def apply(state: UInt)(implicit sourceInfo: SourceInfo): UInt = {
    requireIsHardware(state, "SvPLRUSelectTreeExplicit state")
    require(state.isWidthKnown && state.getWidth > 0,
      "SvPLRUSelectTreeExplicit requires a known, positive state width")
    val ways = state.getWidth + 1
    require((ways & (ways - 1)) == 0,
      s"SvPLRUSelectTreeExplicit state width must be one less than a power of two, got ${state.getWidth}")

    val plruSelector = Module(new SvPLRUSelectTreeExplicit(ways))
    plruSelector.io.state := state
    plruSelector.io.victimWay
  }
}
