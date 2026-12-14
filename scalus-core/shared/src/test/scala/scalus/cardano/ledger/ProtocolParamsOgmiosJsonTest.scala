package scalus.cardano.ledger

import org.scalatest.funsuite.AnyFunSuite
import scalus.json.Json

import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets

class ProtocolParamsOgmiosJsonTest extends AnyFunSuite {

    /** In lowest terms, as the readers give them. */
    private def u(n: Long, d: Long) = UnitInterval(n, d).reduce

    /** Every field has a value of its own, so a field read from the wrong place shows. */
    private val expected = ProtocolParams(
      collateralPercentage = 150,
      committeeMaxTermLength = 146,
      committeeMinSize = 7,
      costModels = CostModels(
        Map(
          0 -> IndexedSeq(101L, 102L, -103L),
          1 -> IndexedSeq(201L, 202L),
          2 -> IndexedSeq(301L, 302L, 303L, 304L)
        )
      ),
      dRepActivity = 21,
      dRepDeposit = 500000001,
      dRepVotingThresholds = DRepVotingThresholds(
        motionNoConfidence = u(51, 100),
        committeeNormal = u(52, 100),
        committeeNoConfidence = u(53, 100),
        updateToConstitution = u(54, 100),
        hardForkInitiation = u(55, 100),
        ppNetworkGroup = u(56, 100),
        ppEconomicGroup = u(57, 100),
        ppTechnicalGroup = u(58, 100),
        ppGovGroup = u(59, 100),
        treasuryWithdrawal = u(61, 100)
      ),
      executionUnitPrices = ExUnitPrices(
        priceMemory = NonNegativeInterval(577, 10000),
        priceSteps = NonNegativeInterval(721, 10000000)
      ),
      govActionDeposit = 100000000001L,
      govActionLifetime = 8,
      maxBlockBodySize = 90112,
      maxBlockExecutionUnits = ExUnits(memory = 62000001, steps = 20000000001L),
      maxBlockHeaderSize = 1100,
      maxCollateralInputs = 3,
      maxTxExecutionUnits = ExUnits(memory = 14000001, steps = 10000000001L),
      maxTxSize = 16385,
      maxValueSize = 5000,
      minFeeRefScriptCostPerByte = 15,
      minPoolCost = 170000000,
      monetaryExpansion = u(3, 1000),
      poolPledgeInfluence = NonNegativeInterval(3, 10),
      poolRetireMaxEpoch = 18,
      poolVotingThresholds = PoolVotingThresholds(
        motionNoConfidence = u(62, 100),
        committeeNormal = u(63, 100),
        committeeNoConfidence = u(64, 100),
        hardForkInitiation = u(65, 100),
        ppSecurityGroup = u(66, 100)
      ),
      protocolVersion = ProtocolVersion(10, 2),
      stakeAddressDeposit = 2000001,
      stakePoolDeposit = 500000002,
      stakePoolTargetNum = 500,
      treasuryCut = u(1, 5),
      txFeeFixed = 155381,
      txFeePerByte = 44,
      utxoCostPerByte = 4310
    )

    /** The Ogmios v7 `result` of `queryLedgerState/protocolParameters` that encodes [[expected]].
      */
    private val ogmios: String =
        """{
          |  "minFeeCoefficient": 44,
          |  "minFeeConstant": {"ada": {"lovelace": 155381}},
          |  "minFeeReferenceScripts": {"range": 25600, "base": 15, "multiplier": 1.2},
          |  "minUtxoDepositCoefficient": 4310,
          |  "minUtxoDepositConstant": {"ada": {"lovelace": 0}},
          |  "maxBlockBodySize": {"bytes": 90112},
          |  "maxBlockHeaderSize": {"bytes": 1100},
          |  "maxTransactionSize": {"bytes": 16385},
          |  "maxValueSize": {"bytes": 5000},
          |  "stakeCredentialDeposit": {"ada": {"lovelace": 2000001}},
          |  "stakePoolDeposit": {"ada": {"lovelace": 500000002}},
          |  "stakePoolRetirementEpochBound": 18,
          |  "stakePoolPledgeInfluence": "3/10",
          |  "minStakePoolCost": {"ada": {"lovelace": 170000000}},
          |  "desiredNumberOfStakePools": 500,
          |  "monetaryExpansion": "3/1000",
          |  "treasuryExpansion": "1/5",
          |  "collateralPercentage": 150,
          |  "maxCollateralInputs": 3,
          |  "plutusCostModels": {
          |    "plutus:v1": [101, 102, -103],
          |    "plutus:v2": [201, 202],
          |    "plutus:v3": [301, 302, 303, 304]
          |  },
          |  "scriptExecutionPrices": {"memory": "577/10000", "cpu": "721/10000000"},
          |  "maxExecutionUnitsPerTransaction": {"memory": 14000001, "cpu": 10000000001},
          |  "maxExecutionUnitsPerBlock": {"memory": 62000001, "cpu": 20000000001},
          |  "maxReferenceScriptsSizePerTransaction": {"bytes": 204800},
          |  "maxReferenceScriptsSizePerBlock": {"bytes": 1048576},
          |  "stakePoolVotingThresholds": {
          |    "noConfidence": "62/100",
          |    "constitutionalCommittee": {"default": "63/100", "stateOfNoConfidence": "64/100"},
          |    "hardForkInitiation": "65/100",
          |    "protocolParametersUpdate": {"security": "66/100"}
          |  },
          |  "constitutionalCommitteeMinSize": 7,
          |  "constitutionalCommitteeMaxTermLength": 146,
          |  "governanceActionLifetime": 8,
          |  "governanceActionDeposit": {"ada": {"lovelace": 100000000001}},
          |  "delegateRepresentativeVotingThresholds": {
          |    "noConfidence": "51/100",
          |    "constitutionalCommittee": {"default": "52/100", "stateOfNoConfidence": "53/100"},
          |    "constitution": "54/100",
          |    "hardForkInitiation": "55/100",
          |    "protocolParametersUpdate": {
          |      "network": "56/100", "economic": "57/100", "technical": "58/100",
          |      "governance": "59/100"
          |    },
          |    "treasuryWithdrawals": "61/100"
          |  },
          |  "delegateRepresentativeDeposit": {"ada": {"lovelace": 500000001}},
          |  "delegateRepresentativeMaxIdleTime": 21,
          |  "version": {"major": 10, "minor": 2}
          |}""".stripMargin

    /** `json` with the value at `path` removed, or replaced by `value` when it is given. */
    private def edited(json: String, path: List[String], value: Option[String] = None): String = {
        val tree = Json.read(json)
        val parent = path.init.foldLeft(tree)(_(_))
        value match
            case Some(text) => parent(path.last) = Json.read(text)
            case None       => parent.obj.remove(path.last)
        Json.write(tree)
    }

    test(
      "fromOgmiosJson reads every field from its place, as Blockfrost's JSON of the same values"
    ) {
        // spec [kupmios.ogmios.params-entry]
        val blockfrost = ProtocolParams.toBlockfrostJson(expected)
        val fromOgmios = ProtocolParams.fromOgmiosJson(ogmios)
        assert(fromOgmios == ProtocolParams.fromBlockfrostJson(blockfrost))
        assert(ProtocolParams.diff(expected, fromOgmios) == Seq.empty)
    }

    test("fromOgmiosJson reads an InputStream as it reads a String") {
        // spec [kupmios.ogmios.params-entry]
        val stream = new ByteArrayInputStream(ogmios.getBytes(StandardCharsets.UTF_8))
        assert(ProtocolParams.fromOgmiosJson(stream) == expected)
    }

    test("fromOgmiosJson reads a lovelace amount past 2^53 exactly") {
        val big = "9007199254740993"
        val json = edited(ogmios, List("governanceActionDeposit", "ada", "lovelace"), Some(big))
        assert(ProtocolParams.fromOgmiosJson(json).govActionDeposit == 9007199254740993L)
    }

    test("fromOgmiosJson fails on a missing required field and names it") {
        // spec [kupmios.ogmios.params-strict]
        for path <- List(
              List("minFeeCoefficient"),
              List("maxTransactionSize"),
              List("maxValueSize"),
              List("plutusCostModels"),
              List("scriptExecutionPrices", "cpu"),
              List("delegateRepresentativeVotingThresholds", "constitution"),
              List("stakePoolVotingThresholds", "protocolParametersUpdate", "security"),
              List("minFeeReferenceScripts"),
              List("version", "minor")
            )
        do {
            val thrown = intercept[IllegalArgumentException](
              ProtocolParams.fromOgmiosJson(edited(ogmios, path))
            )
            assert(thrown.getMessage.contains(path.last), s"$path: ${thrown.getMessage}")
            assert(thrown.getMessage.contains("Ogmios"), thrown.getMessage)
        }
    }

    test("fromOgmiosJson accepts the v7 and the v6 name of the reference scripts size") {
        // spec [kupmios.ogmios.params-v6-name]
        val v7 = edited(ogmios, List("maxReferenceScriptsSizePerBlock"))
        val v6 = Json.read(v7)
        v6.obj.remove("maxReferenceScriptsSizePerTransaction")
        v6("maxReferenceScriptsSize") = Json.read("""{"bytes": 204800}""")
        assert(ProtocolParams.fromOgmiosJson(v7) == expected)
        assert(ProtocolParams.fromOgmiosJson(Json.write(v6)) == expected)
    }

    test("fromOgmiosJson reads the v6 name too: a malformed value under it fails") {
        // spec [kupmios.ogmios.params-v6-name]: shows the v6 name is read, not skipped.
        val v6 = Json.read(edited(ogmios, List("maxReferenceScriptsSizePerTransaction")))
        v6("maxReferenceScriptsSize") = Json.read("""{"bytes": "many"}""")
        val thrown =
            intercept[IllegalArgumentException](ProtocolParams.fromOgmiosJson(Json.write(v6)))
        assert(thrown.getMessage.contains("maxReferenceScriptsSize"), thrown.getMessage)
    }

    test("fromOgmiosJson reads a plutus:v4 cost model under the language id of PlutusV4") {
        // spec [kupmios.ogmios.params-entry]
        val json = edited(ogmios, List("plutusCostModels", "plutus:v4"), Some("[401, 402]"))
        val models = ProtocolParams.fromOgmiosJson(json).costModels.models
        assert(models(Language.PlutusV4.languageId) == IndexedSeq(401L, 402L))
        assert(models.size == 4)
    }

    test("fromOgmiosJson fails on an unknown Plutus language, it does not drop it") {
        // spec [kupmios.ogmios.params-strict]
        val json = edited(ogmios, List("plutusCostModels", "plutus:v9"), Some("[1]"))
        val thrown = intercept[IllegalArgumentException](ProtocolParams.fromOgmiosJson(json))
        assert(thrown.getMessage.contains("plutus:v9"), thrown.getMessage)
    }

    test("fromOgmiosJson refuses the JSON-RPC envelope") {
        // spec [kupmios.ogmios.params-input]
        val envelope = s"""{"jsonrpc": "2.0", "method": "queryLedgerState/protocolParameters",
                          |"result": $ogmios, "id": null}""".stripMargin
        val thrown = intercept[IllegalArgumentException](ProtocolParams.fromOgmiosJson(envelope))
        assert(thrown.getMessage.contains("Ogmios"), thrown.getMessage)
    }
}
