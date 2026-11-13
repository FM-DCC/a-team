package ateams.frontend

import caos.frontend.Configurator.*
import caos.frontend.{Configurator, Documentation}
import caos.view.*
import ateams.backend.*
import ateams.syntax.Program.ASystem
import ateams.syntax.{Program, Show}
import ateams.backend.Semantics.St
import caos.sos.SOS
import ateams.backend.Semantics.Loc

/** Object used to configure which analysis appear in the browser */
object CaosConfig extends Configurator[ASystem]:
  val name = "<span class=\"ateam\">A-Team</span> – Animator of Team Automata with asynchronous communication"
  override val shortName = Some("A-Team") // used in the title of the browser tab
  override val languageName: String = "Input program"

  /** Parser, converting a string into a System in A-Teams */
  val parser =
    ateams.syntax.Parser.parseProgram
      .andThen(Preprocess.apply)
      // .andThen(preProcess)

  /** Examples of programs that the user can choose from. The first is the default one. */
  val examples = List(
//    "ex0"
//      -> "acts\n  default: fifo, 1->1;\n  coin; coffee;\n\nproc\n CM = coin!cs.coffee?.CM\n CS = coin?.coffee!.CS\nin\n CM||cs:CS"
//      -> "Experiment",
    "coffee-sync"
      -> "acts\n  default: sync, 1->1;\n  coin; coffee;\n  // other supported examples:\n  // fifo\n  // unsorted\n  // fifo @ rcv,\n  // fifo @ snd\n  // fifo @ snd-rcv\n  // fifo @ global\n  // 1..3 -> 4...5\n  // 1 -> 0..*\n\nproc\n Usr  = coin!.tau.coffee?.Usr\n Mach = pub.coin?.coffee!.Mach\ninit\n Usr || Mach"
      -> "Simple coffee with synchronous channels",
    "coffee-async"
      -> "acts\n  default: fifo, 1->1;\n  coin; coffee;\n  pub: 1->0;\n\nproc\n Usr  = coin!m.coffee?.Usr\n Mach = pub!.coin?.coffee!u.Mach\ninit\n u:Usr||m:Mach"
      -> "Asynchronous version of the coffee machine with FIFO channels",
    "coffee-async-leave"
      -> "acts\n  default: fifo@rcv, 1->1;\n  coin; coffee;\n\nproc\n // User may leave\n Usr  = coin!m.coffee?.(leave+Usr)\n Mach = coin?.coffee!u.Mach\n // Add an extra coin\n Usr2 = coin!m.Usr\ninit\n u:Usr2||m:Mach"
      -> "Variation of the asynchronous coffee machine with an extra coin and a terminating option, to create orphan messages.",
    "race-sync"
      -> "acts\n  start:  1->2, sync;\n  finish: 1->1, sync;\nproc\n Ctr = start!.finish?.finish?.Ctr\n R = start?.finish!.R\ninit\n Ctr || R || R"
      -> "Synchronous runner example, without internal actions",
    "race@rcv"
      -> "acts\n  start:  1->2, fifo@rcv;\n  finish: 2->1, fifo@rcv;\nproc\n Ctr = start!r1,r2.finish?.Ctr\n R = start?.finish!c.R\ninit\n c:Ctr || r1:R || r2:R"
      -> "Race async - both actions send asynchronously, with a buffer for each receiver. This results in more states (10) than the synchronous version (2).",
    "race@snd"
      -> "acts\n  start:  1->2, fifo@snd;\n  finish: 2->1, fifo@snd;\nproc\n Ctr = start!.finish?r1,r2.Ctr\n R = start?c.finish!.R\ninit\n c:Ctr || r1:R || r2:R"
      -> "Race async - both actions send asynchronously, with a buffer for each sender. This is problematic because a runner can start, finish, and start again, consuming a start message that was meant to the other runner (causing a deadlock).",
    "race@global"
      -> "acts\n  start:  1->2, fifo@global;\n  finish: 2->1, fifo@global;\nproc\n Ctr = start!.finish?.Ctr\n R = start?.finish!.R\ninit\n Ctr || R || R"
      -> "Race async - both actions send asynchronously, with a single shared FIFO buffer for eveyone. This results in more states (9) than the synchronous version (2), and one less than the receiver, and allows a runner to start twice before the other starts.",
    "race-sync-async"
      -> "\nacts\n start:  1->2, sync;\n finish: 2->1, fifo@rcv;\nproc\n Ctr = start!.finish?.Ctr\n R = start?.\n     finish!c.R\ninit\n c:Ctr || r1:R || r2:R"
      -> "Race sync & async - <code>start</code> action sends synchronously, while the <code>finish</code> action sends asynchronously, with a single FIFO buffer at the controller. This results in a very small specification and state space, probably closer to the developer's intention.",
    "race@unbounded"
      -> "acts\n  start:  1->2, sync;\n  rest:   1->2, fifo@rcv;\n  finish: 2->1, fifo@rcv;\nproc\n Ctr = start!.finish?.Ctr\n     + rest!r1,r2.Ctr\n R = start?.finish!c.R\n   + rest?.R\ninit\n c:Ctr || r1:R || r2:R"
      -> "Variation of the race example with an unbounded fifo growing forever.",
    "race@errors"
      -> "acts start:  1->2, sync;\n     finish: 2->1, fifo@snd;\nproc Ctr = start!.finish?r1.Ctr\n\t\t R = start?.finish!c.R\ninit c:Ctr || r1:R || r2:R"
      -> "Race variation with type errors (ill-formed).",
    "race@bt-error"
      -> "acts\n  start:  1->2, fifo@global;\n  finish: 2->1, unsorted@global;\nproc\n Ctr = start!.finish?.Ctr\n R = start?.finish!.R\ninit\n c:Ctr || r1:R || r2:R"
      -> "Race variation with buffer-type errors (ill-formed).",
    "race-protocol"
      -> "acts\n  start:  1->2, sync;\n  finish: 2->1, fifo@snd;\n\nprot\n  Race = ctr -> r1,r2:start.\n         r1,r2 -> ctr:finish.\n         Race\ninit\n  Race"
      -> "Race variation where the protocol is described in a new \"prot\" block, communicating with an existing process.",
    "race-protocol-log"
      -> "acts\n  start:  1->2, sync;\n  finish: 2->1, fifo@snd;\n  log; // default is 1->1, sync;\n\nproc\n	// receiving logs from the Race\n  Logger = log? . Logger\nprot\n  Race = ctr -> r1,r2:start.\n         r1,r2 -> ctr:finish.\n         ctr->[_]:log. // or \"ctr->[srv]:log.\"\n         Race\ninit\n  Race || srv:Logger"
      -> "Race variation where the protocol is described in a new \"prot\" block, communicating with an existing process. The protocol also sends a log message to a logger process, which is defined in the \"proc\" block.",
    "By corinne"
      -> "acts\n  default: sync; //fifo@rcv; // fifo@global (prob)\n  req; res; ok; cnt;\n  noRef; ref; bye;\n\nprot\n	P0 = c->s:req\n  	  .s->c:res\n    	.P2\n  P0 = c->s:req\n      .s->c:res\n      .P2\n  P2 = s->l:cnt.P3\n  P3 = c->s:ok .P0\n     + c->s:ref.P4\n     + c->s:bye\n      .s->l:bye\n  P4 = s->c:res  .P2\n     + s->c:noRef.P3\n\ninit\n	P0"
      -> "Example borrowed from [1] used to demonstrate the Corinne tool for choreographic automata. In Corine interactions are synchronous, hence variations with asynchronous communication of the same protocol are only possible in ATeam.</br></br> [1] Orlando S., Pasquale V.D., Barbanera F., Lanese I., Tuosto E. (2021). <a href=\"https://doi.org/10.1007/978-3-030-90636-8_5\">Corinne, a Tool for Choreography Automata</a>. Cham : Springer Science and Business Media Deutschland GmbH.",
    "priority-queue"
      -> "// Illustrating priority queues\nacts\n	default: prioqueue@rcv;\n           //fifo@rcv;\n  a:  1->1;\n  b: 1->1;\nproc\n A = a!c.a!c\n B = b!c\n C = a?.C + b?.C\n \ninit\n a:A || b:B || c:C"
      -> "Example of a system with a priority queue, where the order of messages is not FIFO but based on the lexicographic order of their names. In this example, the message 'a' has higher priority than 'b', so if both are sent, 'a' will be received first.",
    "2PC async"
      -> "acts\n	// 1st phase\n  ask: fifo@snd, 1->2;\n  ok:  fifo@rcv, 1->1;\n  ko:  fifo@rcv, 1->1; \n  // 2nd phase\n  commit: fifo@snd, 1->2;\n  fail:   fifo@snd, 1->2;\ninit\n l:Leader || p1:Part || p2:Part\nproc\n Leader  = ask!.Get2\n Get2 = ok?.Get1 + ko?.NGet1\n Get1 = ok?.commit!.Leader +\n        ko?.fail!.Leader\n NGet1 = ok?.fail!.Leader +\n         ko?.fail!.Leader\n Part = ask?l.(ok!l.Repl +\n               ko!l.Repl)\n Repl = commit?l.work.Part +\n        fail?l.Part"
      -> "Asynchronous model of the distributed two phase protocol (2PC)",
    "2PC sync"
      -> "acts\n	// 1st phase\n  ask: sync, 1->2;\n  ok:  sync, 1->1;\n  ko:  sync, 1->1; \n  // 2nd phase\n  commit: sync, 1->2;\n  fail:   sync, 1->2;\ninit\n l:Leader || p1:Part || p2:Part\nproc\n Leader  = ask!.Get2\n Get2 = ok?.Get1 + ko?.NGet1\n Get1 = ok?.commit!.Leader +\n        ko?.fail!.Leader\n NGet1 = ok?.fail!.Leader +\n         ko?.fail!.Leader\n Part = ask?l.(ok!l.Repl +\n               ko!l.Repl)\n Repl = commit?l.work.Part +\n        fail?l.Part"
      -> "Synchronous version of the distributed two phase protocol (2PC)",
    "healthcare-sync"
      -> "acts\n  default: sync; // fifo@snd-rcv;\n  fndCor; assRes; perFunc; mkPropRHS; gvCrite; proAcc; chkAut; rptAut; chkPol; confChkPol; proCriteEV; confCriteEV; seekAcc; forAcc; perInvs; rptInvs; decAcc; grntAcc; manVer; chkAutAcc; tecAss; rptTec; tcAss; rtTec; rprTec; sndPro; takAct; rptMon;\n\nproc\n  GDH =   fndCor!rC. \n          assRes!rCOO. \n          perFunc!rCOO. \n          Loop1GDH  | Loop3GDH | Loop5GDH\n  Loop1GDH = proAcc?rCOO. Loop1GDH\n  Loop3GDH = chkPol?rCOO. confChkPol!rCOO. Loop3GDH\n  Loop5GDH = seekAcc?lHA. forAcc!rCOO.  \n          (Loop5GDH\n           +\n           Loop51GDH)\n  Loop51GDH= (sndPro?rCOO.\n              takAct!lHA.\n              Loop5GDH\n              +\n              rptMon?rCOO.\n              takAct!lHA.\n              Loop5GDH)\n\n  RC =  fndCor?gDH. \n        mkPropRHS?rCOO. \n        gvCrite!rHS.\n        Loop4RC\n  Loop4RC = proCriteEV?oTAM. confCriteEV!oTAM. Loop4RC\n\n\n  RCOO = assRes?gDH. \n         perFunc?gDH. \n         mkPropRHS!rC. \n         Loop1RCOO | Loop2RCOO | Loop3RCOO | Loop5RCOO\n  Loop1RCOO = proAcc!gDH. Loop1RCOO\n  Loop2RCOO = chkAut!aC. rptAut?aC. Loop2RCOO\n  Loop3RCOO = chkPol!gDH. confChkPol?gDH. Loop3RCOO\n  Loop5RCOO = forAcc?gDH. perInvs!hAS. rptInvs?hAS.\n          ((decAcc!lHA. Loop5RCOO)\n           +\n           (grntAcc!lHA. manVer!oTA. Loop51RCOO +\n            manVer!oTA. grntAcc!lHA. Loop51RCOO))\n  Loop51RCOO = rprTec?oTAM.\n          ( sndPro!gDH. Loop5RCOO\n            +\n            rptMon!gDH. Loop5RCOO)\n\n  RHS = gvCrite?rC\n\n  AC = chkAut?rCOO. rptAut!rCOO. AC\n\n  OTAM = Loop4OTAM | Loop5OTAM\n  Loop4OTAM = proCriteEV!rC. confCriteEV?rC. Loop4OTAM\n  Loop5OTAM = chkAutAcc?oTA.\n     tecAss!eV. rptTec?eV.\n     tcAss!eT.  rtTec?eT.\n     rprTec!rCOO. Loop5OTAM\n\n  LHA = seekAcc!gDH.      \n          ((decAcc?rCOO. LHA)\n           +\n           (grntAcc?rCOO. takAct?gDH. LHA))\n\n  OTA = manVer?rCOO. chkAutAcc?oTAM. OTA\n\n  ET = tcAss?oTAM. rtTec!oTAM. ET\n\n  EV =  tecAss?oTAM. rptTec!oTAM. ET\n\n  HAS = perInvs?rCOO. rptInvs!rCOO. HAS\n\ninit\n  rC:RC || gDH:GDH || rCOO:RCOO || rHS:RHS ||\n  aC:AC || lHA:LHA || oTAM:OTAM || oTA:OTA ||\n  eT:ET || eV:EV   || hAS:HAS"
      -> "Healthcare example (realisable version), from Pal et al. in an ICTAC'25 publication using pomsets to analyse realisability. Our version uses synchronous communication, also described by Pal et al. When using instead asynchronous communication, an unbounded buffer is found.",
    "healthcare-prot (wip)"
      -> "acts\n  default: sync; // fifo@snd-rcv;\n	fndcor; assres; perfunc;\n  mkproprhs; gvcrite; proacc;\n  chkaut; rptaut; chkpol; confchkpol;\n  confcriteev; seekacc; proCriteev; \n  foracc; perinvs; rptinvs; decacc; grntacc; manver; chkautacc; tecass; rpttec; tcass; rttec; rprtec; sndpro; takact; rptmon;\n\nprot\nGi = gdh->rc: fndcor.gdh->rcoo: assres.gdh->rcoo: perfunc.\n     rcoo->rc: mkproprhs. rc->rhs : gvcrite . Gta\n\nGta = Gr1\n   | Gr2\n   | Gr3\n   | Gr4\n   | Ga\n\nGr1 = rcoo ->gdh: proacc. Gr1\nGr2 = rcoo -> ac: chkout. ac->rcoo: rptinvs. Gr2\nGr3 = rcoo->ghd: chkpol. ghd->rcoo: confchkpol. Gr3\nGr4 = rc -> otm: proCriteev.rc->otam: confcriteev. Gr4\n\nGa = lha->gdh: seekacc. gdh->rcoo: foracc.\n     rcoo->has: perinvs. has->rcoo: rtpinvs. (\n        rcoo->lha: decacc. Ga +\n        rcoo->lha: gnrtacc. rcoo->ota: manver. Ga2 +\n        rcoo->ota: manver. rcoo->lha: gnrtacc. Ga2\n      )\nGa2 = // Ga3.\n      rcoo->gdh: sndpro. Ga +\n      rcoo->gdh: rptmon. gdh -> lha: takact. Ga\n\ninit\n  Gi"
      -> "Healthcare example (experiment with protocols), from Pal et al. in an ICTAC'25 publication using pomsets to analyse realisability. Our version uses synchronous communication, also described by Pal et al. When using instead asynchronous communication, an unbounded buffer is found.",
  )

  /** Description of the widgets that appear in the dashboard. */
  val widgets = List(
    // htmlLeft[ASystem]("""
    //         |<button class="tgBtn" id="Hide comm-props">Hide comm-props</button>
    //         |<button class="tgBtn" id="Max buffers' sizes">Max buffers' sizes</button>
    //         |""".stripMargin),
    //         // |<button class="tgBtn" id="Hide semantics">Hide semantics</button>
    //         // |<button class="tgBtn" id="Hide state space info">Hide state space info</button>
    "check well-formed" -> check(x => ateams.backend.TypeCheck.check(x).toSeq),
    "View pretty data" -> view[ASystem](Show.apply, Code("haskell")).moveTo(1),
    "Architectural view (WiP)" ->
      view[ASystem](x => ateams.backend.FindStructure(x),Mermaid),
    // "Architectural view (txt)" ->
    //   view[ASystem](x => ateams.backend.FindStructure(x),Text).expand,
    "Well-behaved?" ->
      view[ASystem](x => ateams.backend.BehaviourCheck.randomWalk(St(x,Map()))._3.mkString("\n"), Text),
    "Well-behaved? (without responsiveness/receptiveness)" ->
      view[ASystem](x => 
          try 
            val strs = ateams.backend.BehaviourCheck.randomWalk(St(x,Map()))
                            ._3.filterNot(_.startsWith("[strong-"))
            if strs.isEmpty then
              "No problems found (except possible responsiveness/receptiveness issues, which are hidden)."
            else strs.mkString("\n")
          catch case e: Throwable =>
            s"Well-formedness error while checking behaviour:\n${e.getMessage}"
        , Text).expand, //.hide,
    "Run semantics" -> steps(e=>St(e,Map()), Semantics, x=>Show/*.short*/(x), Show(_), Text).expand,
    "Run semantics (diagram)" -> 
      steps(HistSemantics.initial, HistSemantics, x=>HistSemantics.hstToMermaid/*Show/.short*/(x), Show(_), Mermaid),
    // "Run semantics 2-txt" -> 
      // steps(HistSemantics.initial, HistSemantics, x=>HistSemantics.hstToMermaid/*Show/.short*/(x), Show(_), Text).expand,
    "Build LTS" -> lts((e:ASystem)=>St(e,Map ()), Semantics, Show.showBuffers, Show(_)), //.moveTo(1),
    // "Build LTS (explore)" -> ltsExplore((e:ASystem)=>St(e,Map ()), Semantics, Show.showBuffers, Show(_)), //.moveTo(1),
    "Local components" ->
      viewMerms((sy: ASystem) =>
        for (nm,proc) <- sy.main.toList yield
            s"$nm:${Show(proc)}" -> SOS.toMermaid[Program.LAct,Program.LProc](
              // SOS semantics for processes, which is needed to compute the local components of each agent.
              // We use the same semantics as for the global system, but only looking at the transitions
              // of the process of that agent.
              new SOS[Program.LAct,Program.LProc] {
                override def next[A >: Program.LAct](p: Program.LProc): Set[(A, Program.LProc)] =
                  Semantics.nextProc(p)(using St(sy,Map())).asInstanceOf[Set[(A,Program.LProc)]]
              }  ,
              proc, // initial state
              // displaying states
              {  case Program.Proc.ProcCall(p)  => p
                 case _ => ""}, 
              Show(_), // displaying labels
              80 // max size
            )).expand,
    "Number of states and edges"
      -> view((sy:ASystem) => {
          val (st,eds,done) = SOS.traverse(Semantics,St(sy,Map()),2000)
          //s"== Full state space ==" +
          (if !done then s"(Stopped after traversing ${st.size} states and $eds transitions.)"
           else s"States: ${st.size}\nEdges: $eds")
        },
        Text),
    "Maximum buffers' sizes" -> view((sy:ASystem) => 
      var done=false
      (for max <- List(250,500,1000,2000,4000) if !done yield {
          val (maxSizes,edges,done2) = BufferSizes(sy,max)
          done = done || done2
          s"== Traversed $edges edges (max: ${maxSizes.values.maxOption.getOrElse(0)}; ${if done2 then "done" else "still more to go"}) ==\n" +
            (if maxSizes.isEmpty then "No buffers found."
            else maxSizes.map(b => s"- Buffer ${Show(b._1)}: max size ${b._2}").mkString("\n"))
        }).mkString("\n"),
        Text).hide,

    //// Other possible widgets to add:
    // "View structure" -> view(Show.mermaid, Mermaid),
    // "Well-formed?" -> view[ASystem](x => ateams.backend.TypeCheck.pp(x), Text).expand,
    // "getLocs" -> view[ASystem](x => TypeCheck.getAllLocs(x).mkString("\n"), Text).expand,
    // "getLocsBT" -> view[ASystem](x => TypeCheck.checkBTypes(x).mkString("\n"), Text).expand,
    // "Build LTS (explore)" -> ltsExplore(e=>e, Semantics, x=>Show(x.main), _.toString),
    // "Find strong bisimulation (given a program \"A ~ B\")" ->
    //   compareStrongBisim(Semantics, Semantics,
    //     (e: CCSSystem) => CCSSystem(e.defs, e.main, None),
    //     (e: CCSSystem) => CCSSystem(e.defs, e.toCompare.getOrElse(Program.Term.End), None),
    //     Show.justTerm, Show.justTerm, _.toString),
  )
  override val toggles: List[Toggle] = List(
    "Well-behaved" -> Set("Well-behaved?") -> false,
    "Well-behaved (simpler)" -> Set("Well-behaved? (without responsiveness/receptiveness)"),
    "hide" -> Set("2PC async","2PC sync","hide") -> false, // also hide the button
    //  "Hide semantics" -> Set("Run semantics", "Build LTS", "Local components"),
    //  "Hide state space info" -> Set("Number of states and edges"),
    //  "Max buffers' sizes" -> Set("Maximum buffers' sizes") -> false,
    //  "Structure" -> Set("Find structure (WiP)") -> false,
     "More..." -> Set("Maximum buffers' sizes","Architectural view (WiP)","priority-queue",
        "race-protocol-log","race-protocol","View pretty data","By corinne") -> false,
  )

  //// Documentation below

  /** Information that appears in the footer of the UI */
  override val footer: String =
    """Animator of Asynchronous Team Automata, using the
      | CAOS libraries, as a companion to an <a target="_blank" href="https://jose.proenca.org/publication/fm-ateam-2026/">FM 2026 paper</a>. Source code available online:
      | <a target="_blank" href="https://github.com/FM-DCC/a-team">
      | https://github.com/FM-DCC/a-team</a>.""".stripMargin

  private val sosHelp:String =
    """The rules for a program ⟨γ;σ;ρ⟩ are presented below, where
      |  γ maps the actions to their synchronisation types,
      |  σ maps process names to their definitionsm, and
      |  ρ maps agent names to their processes.
      |
      |    <img src="img/sync.jpg" style="width: 100%;" alt="Rules for synchronnous communication"/>
      |    <img src="img/send.jpg" style="width: 100%;" alt="Rules for asynchronnous sending actions"/>
      |    <img src="img/rcv.jpg" style="width: 100%;" alt="Rules for asynchronnous receiving actions"/>.
      |""".stripMargin

  /**
    * Help information that appears when clicking on the "?" next to the name of each widget.
    * The first string is the title of the section,
    * the second is a short description, and
    * the third is the content that appears when clicking on it.
    */
  override val documentation: Documentation = List(
    languageName -> "More information on the syntax of A-Team" ->
      ("A program in A-Team consists of <ul><li> [acts] a set of action declarations with their associated synchronisation types," +
      "</li><li> [proc] a set of process definitions, and</li><li> [init] a set of processes in parallel.</li></ul>" +
      "The grammar for processes is given by:\n" +
      "<pre>P := K |0 |α.P |P + P\nα:= a! |a? |a!n |a?n</pre>" +
      "\n Possible syncronisation types are \"sync\", \"fifo\", or \"unsorted\", and can also have a bound on the number" +
      "of receiving and sending agents, and a location type for the buffers (@snd, @rcv, @snd-rcv, or @global)."),
    "Well-behaved?" -> "More information on the well-behavedness rules" ->
      """These rules traverse the full state-space while checking for properties that may be undesriable, such as:
        |<ul>
        |  <li>Receptiveness and Responsiveness</li>
        |  <li>Absence of orphan messages</li>
        |  <li>Absence of infinite buffers</li>
        |  <li>Absence of deadlocks</li>
        |</ul>
        |""".stripMargin,
    "Run semantics" -> "More information on the semantic rules" -> sosHelp,
    "Build LTS" -> "More information on the semantic rules" -> sosHelp,
    "Local components" -> "More information on the behaviour of processes" ->
      ("The operational rules for processes are given by traditional CCS, presented below.\n\n" +
      "<img src=\"img/ccs.jpg\" style=\"width: 100%;\" alt=\"Rules for CCS processes\"/>"),
  )
