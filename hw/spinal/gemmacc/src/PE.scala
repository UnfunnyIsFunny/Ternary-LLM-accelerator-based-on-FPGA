package gemmacc.src
import spinal.core._
import spinal.lib._
import gemmacc.SystemConfig
import gemmacc.{TileInputType, TileOperationType}

class PE(isAccumulator: Boolean = false, inputWidthX: Int = 8, inputWidthW: Int=8, accumWidth: Int = 32, conf: SystemConfig) extends Component {
  
  val K_TILE = conf.K_TILE
  val M_TILE = conf.M_TILE
  val N_TILE = conf.N_TILE

  val io = new Bundle {
 
    val inputData = slave Stream Bits(Math.max(conf.W_TILE_SIZE, Math.max(conf.X_TILE_SIZE, conf.Y_TILE_SIZE)) bits)
    val inputType = in Bits(TileInputType().getBitsWidth bits)
    val loadStart = in Bool()
    val loadEnd = in Bool()
    val operation = in(TileOperationType())
    val outputData = master Stream Bits(conf.Y_TILE_SIZE bits) 

    //these signals are not defined in the TileIO interface
    //they are simply for our prototype PE which (should) will be replaced anyway
    val enable = in Bool()

    val x_out = out Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)
    val streamX_out = out Bool()
    val computeDone = out Bool()
    val accumulateDone = out Bool()
  }

  val computedTile = Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)) 
  val x_tile_reg = Reg(Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)) 
  val w_tile_reg = Reg(Vec(Vec(UInt(conf.WdataBits bits), N_TILE), K_TILE))
  
  val computeDone = RegInit(False)
  val accumulateDone = RegInit(False)
  
  io.computeDone := computeDone
  io.accumulateDone := accumulateDone

  io.x_out := x_tile_reg

  val outTileReg = Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE))
  io.outputData.payload := outTileReg.asBits
  io.outputData.valid := accumulateDone

  io.streamX_out := RegNext(io.loadStart && io.inputType === TileInputType.X.asBits, init = False)

  // Data Loading 
  when(io.loadStart && io.inputType === TileInputType.X.asBits) {
    val flatXData = io.inputData.payload(conf.X_TILE_SIZE - 1 downto 0)
    x_tile_reg.assignFromBits(flatXData)
    computeDone := False
    accumulateDone := False
  }

  when(io.loadStart && io.inputType === TileInputType.W.asBits) {
    val flatWData = io.inputData.payload(conf.W_TILE_SIZE - 1 downto 0)
    w_tile_reg.assignFromBits(flatWData)
    computeDone := False
    accumulateDone := False
  }
  when(io.enable && io.operation === TileOperationType.ACC){
    val flatAccumData = io.inputData.payload(conf.Y_TILE_SIZE - 1 downto 0)
    val accumTile = Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)

    accumTile.assignFromBits(flatAccumData)

    for(m <- 0 until M_TILE) {
      for(n <- 0 until N_TILE) {
        outTileReg(m)(n) := computedTile(m)(n) + accumTile(m)(n)
      }
    }
    accumulateDone := True
  }

  val k_cnt = Counter(K_TILE)
  val isComputing = RegInit(False)

  when(io.enable && io.operation === TileOperationType.CLEAR) {
    computeDone := False
    accumulateDone := False
    isComputing := False
    k_cnt.clear()
    computedTile.foreach(_.foreach(_ := U(0, conf.YdataBits bits)))
    
  } elsewhen(io.enable && io.operation === TileOperationType.MUL) {
    accumulateDone := False
    computeDone := False
    isComputing := True   
    k_cnt.clear()
  }

  // k_cnt controls the pipeline feed
  when(isComputing) {
    k_cnt.increment()
    when(k_cnt.willOverflowIfInc) {
      isComputing := False
    }
  }

  val x_selected = Vec(UInt(conf.XdataBits bits), M_TILE)
  val w_selected = Vec(UInt(conf.WdataBits bits), N_TILE)

  for(m <- 0 until M_TILE) {
    x_selected(m) := RegNext(Mux(isComputing, x_tile_reg(m)(k_cnt.value), U(0)))
  }
  for(n <- 0 until N_TILE) {
    w_selected(n) := RegNext(Mux(isComputing, w_tile_reg(k_cnt.value)(n), U(0)))
  }

  val math_valid_stage1 = RegNext(isComputing, init = False)
  val math_valid_stage2 = RegNext(math_valid_stage1, init = False)

  val is_first_k_stage1 = RegNext(isComputing && k_cnt.value === U(0), init = False)
  val is_first_k_stage2 = RegNext(is_first_k_stage1, init = False)

  val is_last_k_stage1 = RegNext(isComputing && k_cnt.willOverflowIfInc, init = False)
  val is_last_k_stage2 = RegNext(is_last_k_stage1, init = False)

  when(is_last_k_stage2) {
    computeDone := True
  }

  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      val product = RegNext(x_selected(m) * w_selected(n))
      product.addAttribute("use_dsp", "yes")

      when(math_valid_stage2) {
        if(isAccumulator) {
          computedTile(m)(n) := computedTile(m)(n) + product.resized
        } else {
          when(is_first_k_stage2) {
            computedTile(m)(n) := product.resized
          } otherwise {
            computedTile(m)(n) := computedTile(m)(n) + product.resized
          }
        }
      }
    }
  }
}