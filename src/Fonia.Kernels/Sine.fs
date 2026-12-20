namespace Fonia.Kernels

module Sine =

    let radians =
        OddBody.create
            { Odd1 = SineCoefficients.sineCoefficientOfPower1
              Odd3 = SineCoefficients.sineCoefficientOfPower3
              Odd5 = SineCoefficients.sineCoefficientOfPower5
              Odd7 = SineCoefficients.sineCoefficientOfPower7 }

    let turns =
        OddBody.create
            { Odd1 = SineCoefficients.sineTurnsCoefficientOfPower1
              Odd3 = SineCoefficients.sineTurnsCoefficientOfPower3
              Odd5 = SineCoefficients.sineTurnsCoefficientOfPower5
              Odd7 = SineCoefficients.sineTurnsCoefficientOfPower7 }

module Cosine =

    let radians =
        EvenBody.create
            { Even0 = SineCoefficients.cosineCoefficientOfPower0
              Even2 = SineCoefficients.cosineCoefficientOfPower2
              Even4 = SineCoefficients.cosineCoefficientOfPower4
              Even6 = SineCoefficients.cosineCoefficientOfPower6
              Even8 = SineCoefficients.cosineCoefficientOfPower8 }

    let turns =
        EvenBody.create
            { Even0 = SineCoefficients.cosineTurnsCoefficientOfPower0
              Even2 = SineCoefficients.cosineTurnsCoefficientOfPower2
              Even4 = SineCoefficients.cosineTurnsCoefficientOfPower4
              Even6 = SineCoefficients.cosineTurnsCoefficientOfPower6
              Even8 = SineCoefficients.cosineTurnsCoefficientOfPower8 }
