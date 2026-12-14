package scalus.cardano.node

/** Recorded Ogmios v7 answers, written by hand from the Ogmios schema. Shared by the tests of
  * [[OgmiosProvider]] and [[KupmiosProvider]].
  */
private[node] object OgmiosFixtures {

    /** The `result` of `queryLedgerState/protocolParameters`. */
    val paramsJson: String =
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

    /** The `result` of `queryNetwork/genesisConfiguration` for era `shelley`, without the fields
      * that the provider does not read.
      */
    def genesisJson(startTime: String, network: String): String =
        s"""{"era": "shelley", "startTime": "$startTime", "networkMagic": 42,
           |  "network": "$network", "epochLength": 432000, "slotLength": {"milliseconds": 1000}}""".stripMargin

    /** An era summary, as in the `result` of `queryLedgerState/eraSummaries`. */
    def eraSummary(
        time: Long,
        slot: Long,
        epoch: Long,
        slotLengthMs: Long,
        epochLength: Long
    ): String =
        s"""{"start": {"time": {"seconds": $time}, "slot": $slot, "epoch": $epoch},
           |  "parameters": {"epochLength": $epochLength,
           |                 "slotLength": {"milliseconds": $slotLengthMs}, "safeZone": 4320}}""".stripMargin

    /** The Byron era and a Shelley-like era that starts where mainnet's Shelley starts. */
    val mainnetSummaries: String =
        s"[${eraSummary(0, 0, 0, 20000, 21600)}, ${eraSummary(89856000, 4492800, 208, 1000, 432000)}]"

    val mainnetStart = "2017-09-23T21:44:51Z"
}
