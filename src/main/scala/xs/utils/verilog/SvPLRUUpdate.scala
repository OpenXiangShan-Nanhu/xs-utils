// Chisel wrapper for the SystemVerilog PLRU state update:
//   SvPLRUUpdate.sv -> (state, touch way) -> next state (combinational)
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

/** Tree-PLRU state update (source: sv_plru/SvPLRUUpdate.sv).
  * A touch moves the tree away from `io_touch_way`; the result is the next state value.
  */
class SvPLRUUpdateImpl(ways: Int = 4)
    extends VlogExtModule(Map("WAYS" -> ways)) {
  require(ways > 1 && (ways & (ways - 1)) == 0,
    s"SvPLRUUpdate WAYS must be a power of two greater than one, got $ways")

  val io = IO(new Bundle {
    val raw_state  = Input(UInt((ways - 1).W))
    val touch_way  = Input(UInt(math.max(1, log2Ceil(ways)).W))
    val next_state = Output(UInt((ways - 1).W))
  })

  private val rtl = new VlogRegistry
  override val desiredName: String = rtl.nameOf(SvPLRUUpdateImpl)
  rtl.register(this, SvPLRUUpdateImpl)
}

object SvPLRUUpdateImpl extends VlogModule {
  override val moduleName = "SvPLRUUpdate"

  override def render(ctx: VlogContext): String =
    s"""// VCS coverage exclude_file
       |module ${ctx.selfName} #(
       |  parameter integer WAYS = 4
       |) (
       |  input  wire [WAYS - 2:0]         io_raw_state,
       |  input  wire [$$clog2(WAYS) - 1:0] io_touch_way,
       |  output wire [WAYS - 2:0]         io_next_state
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
       |  generate
       |    if (WAYS < 2 || (WAYS & (WAYS - 1)) != 0) begin : gen_invalid_ways
       |      $$error("SvPLRUUpdate: WAYS must be a power of two greater than one");
       |    end else begin : gen_valid_ways
       |      // Scan one storage node per generate iteration; LEVEL == 0 is the root.
       |      for (genvar n = 0; n < WAYS - 1; n++) begin : gen_node
       |        localparam integer LEVEL  = $$clog2(n + 2) - 1;
       |        // Path decisions from the root to this node.
       |        localparam integer PREFIX = n - ((1 << LEVEL) - 1);
       |        localparam integer POS    = plru_node_pos(LEVEL, PREFIX);
       |
       |        if (LEVEL == 0) begin : gen_root
       |          assign io_next_state[POS] = !io_touch_way[WAY_BITS - 1];
       |        end else begin : gen_branch
       |          wire on_path;
       |          assign on_path = (io_touch_way[WAY_BITS - 1 : WAY_BITS - LEVEL] == LEVEL'(PREFIX));
       |          assign io_next_state[POS] = on_path ? !io_touch_way[WAY_BITS - 1 - LEVEL] : io_raw_state[POS];
       |        end
       |      end
       |    end
       |  endgenerate
       |endmodule
       |""".stripMargin
}

/** Inline wrapper for the combinational state update. */
class SvPLRUUpdate(ways: Int = 4) extends RawModule {
  require(ways > 1 && (ways & (ways - 1)) == 0,
    s"SvPLRUUpdate requires power-of-two ways greater than one, got $ways")

  val io = IO(new Bundle {
    val state     = Input(UInt((ways - 1).W))
    val touchWay  = Input(UInt(math.max(1, log2Ceil(ways)).W))
    val nextState = Output(UInt((ways - 1).W))
  })

  private val core = Module(new SvPLRUUpdateImpl(ways))
  core.io.raw_state := io.state
  core.io.touch_way := io.touchWay
  io.nextState := core.io.next_state
  inlineInstance(this)
}

object SvPLRUUpdate {
  /** Next PLRU state after touching `touchWay`; the way count is inferred from the state width. */
  def apply(state: UInt, touchWay: UInt)(implicit sourceInfo: SourceInfo): UInt = {
    requireIsHardware(state, "SvPLRUUpdate state")
    requireIsHardware(touchWay, "SvPLRUUpdate touchWay")
    require(state.isWidthKnown && state.getWidth > 0,
      "SvPLRUUpdate requires a known, positive state width")
    require(touchWay.isWidthKnown, "SvPLRUUpdate requires a known touch-way width")
    val ways = state.getWidth + 1
    require((ways & (ways - 1)) == 0,
      s"SvPLRUUpdate state width must be one less than a power of two, got ${state.getWidth}")
    val wayWidth = math.max(1, log2Ceil(ways))
    require(touchWay.getWidth == wayWidth,
      s"SvPLRUUpdate touchWay must be $wayWidth bits for $ways ways, got ${touchWay.getWidth}")

    val updater = Module(new SvPLRUUpdate(ways))
    updater.io.state := state
    updater.io.touchWay := touchWay
    updater.io.nextState
  }
}
