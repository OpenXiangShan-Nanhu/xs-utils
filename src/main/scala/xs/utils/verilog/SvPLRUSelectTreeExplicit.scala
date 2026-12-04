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
  * The tree is built bottom-up in one `always_comb`: children are written at lower
  * heights and read only by their parent, so the mux depth stays WAY_BITS-1 while the
  * node array has a single driving process. The node-position arithmetic is inlined
  * (no function call in the loop body) and the decision strings are MSB-aligned, so the
  * loops unroll to constant indices and each update is a pure concatenation. That keeps
  * the original node/mux structure and avoids Verilator's UNOPTFLAT false positive
  * without a lint suppression.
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
       |  input  wire [WAYS - 2:0]         io_select_state,
       |  output wire [$$clog2(WAYS) - 1:0] io_victim_way
       |);
       |  localparam integer WAY_BITS = (WAYS > 1) ? $$clog2(WAYS) : 1;
       |
       |  generate
       |    if (WAYS < 2 || (WAYS & (WAYS - 1)) != 0) begin : gen_invalid_ways
       |      $$error("SvPLRUSelectTreeExplicit: WAYS must be a power of two greater than one");
       |    end else if (WAY_BITS == 1) begin : gen_single_decision
       |      // WAYS == 2: the root's only decision is the victim way itself.
       |      assign io_victim_way = io_select_state[0];
       |    end else begin : gen_valid_ways
       |      logic [WAY_BITS - 1:0] path [0:WAYS - 2];
       |
       |      // Build bottom-up. height 0 = nodes directly above the leaves,
       |      // height WAY_BITS-1 = root. Every node stores its decision string
       |      // MSB-aligned, so a parent prepends its own decision by plain
       |      // concatenation (no shift and no OR).
       |      always_comb begin
       |        integer pos;
       |        integer span;
       |        logic [WAY_BITS - 2:0] child_path;
       |
       |        // Dead defaults: both scratch variables are overwritten before use. They
       |        // keep this block fully assigned for tools that stop unrolling the loops
       |        // at large WAYS and would otherwise infer a latch.
       |        pos        = 0;
       |        span       = 0;
       |        child_path = '0;
       |        for (integer n = 0; n < WAYS - 1; n = n + 1) path[n] = '0;
       |        for (integer height = 0; height < WAY_BITS; height = height + 1) begin
       |          for (integer i = 0; i < WAYS / 2; i = i + 1) begin
       |            if (i < (1 << (WAY_BITS - 1 - height))) begin
       |              // Inline plru_node_pos(level, i). The loop body contains no
       |              // function call, so Verilator unrolls the loops and constant-folds
       |              // every path index below.
       |              pos  = WAYS - 2;
       |              span = WAYS;
       |              for (integer j = 0; j < WAY_BITS; j = j + 1) begin
       |                if (j < (WAY_BITS - 1 - height)) begin
       |                  if (((i >> (WAY_BITS - 2 - height - j)) & 1) != 0)
       |                    pos = pos - 1;
       |                  else
       |                    pos = pos - span / 2;
       |                  span = span / 2;
       |                end
       |              end
       |
       |              if (height == 0) begin
       |                // One decision left: keep it at the MSB of this node's string.
       |                path[pos] = {io_select_state[pos], {(WAY_BITS - 1){1'b0}}};
       |              end else begin
       |                // The child string is MSB-aligned; drop its free LSB and
       |                // prepend this node's decision.
       |                child_path = io_select_state[pos] ? path[pos - 1][WAY_BITS - 1:1]
       |                                                  : path[pos - (1 << height)][WAY_BITS - 1:1];
       |                path[pos] = {io_select_state[pos], child_path};
       |              end
       |            end
       |          end
       |        end
       |      end
       |
       |      assign io_victim_way = path[WAYS - 2];
       |    end
       |  endgenerate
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
