module Builtin where
import Data.List (find)
import Data.Char (ord)
import Syntax

-- lazyk replaces each of these exact terms with a number cell when it loads
-- the program. A number cell applied to one argument `f` is a partial
-- application, and it does not evaluate `f`. Each term must do the same. `I f`
-- evaluates `f`, thus `1` is `succ 0` and not `I`.
churchnums = [
 SLit $ LitStr "`ki", -- 0
 SLit $ LitStr "``s``s`ksk`ki", -- 1 (succ 0)
 SLit $ LitStr "``s``s`kski", -- 2
 SLit $ LitStr "``s`k``ss``s`ssik", -- 3
 SLit $ LitStr "```sii``s``s`kski", -- 4
 SLit $ LitStr "````s``ssks`s``s`kski", -- 5
 SLit $ LitStr "````sii```sss``s`kski", -- 6
 SLit $ LitStr "````s`sis```ssk`s``s`kski", -- 7
 SLit $ LitStr "````s``s`kssi`s``s`kski", -- 8
 SLit $ LitStr "```s`si``si`sk`s``s`ksk", -- 9
 SLit $ LitStr "````si`ss```ssk`s``s`kski", -- 10
 SLit $ LitStr "````s`sss```ssk`s``s`kski", -- 11
 SLit $ LitStr "````s`s`sii`s``s`kski", -- 12
 SLit $ LitStr "````s``s`ssii`s``s`kski", -- 13
 SLit $ LitStr "`````ss`ss``ssk`s``s`kski", -- 14
 SLit $ LitStr "````s``s`s`siii`s``s`ksk`sk", -- 15
 SLit $ LitStr "```s`sii``s``s`kski", -- 16
 SLit $ LitStr "`````ssk`s``s`ksk`s`s`sii", -- 17
 SLit $ LitStr "`````ss`ss`ss`k`s``s`kski", -- 18
 SLit $ LitStr "````ss```ss`ss`ss`k`s``s`kski", -- 19
 SLit $ LitStr "````s`s``sisi`s``s`kski", -- 20
 SLit $ LitStr "````s``ssk`s``sis`s``s`kski", -- 21
 SLit $ LitStr "````s``s`s`ssii`s``s`kski", -- 22
 SLit $ LitStr "````s`s`si``ssk`s``s`kski", -- 23
 SLit $ LitStr "````s`s``s`s`sski`s``s`kski", -- 24
 SLit $ LitStr "````ss``s``ssks`s``s`kski", -- 25
 SLit $ LitStr "````s``s`sss``ss`sk``s`kski", -- 26
 SLit $ LitStr "```sii``s`k``ss``s`ssik", -- 27
 SLit $ LitStr "````s``ss``ssks`s``s`ksk`sk", -- 28
 SLit $ LitStr "`````s`s``s`s`siis``s`kskii", -- 29
 SLit $ LitStr "`````s`s``ss``s`ssks``s`kskii", -- 30
 SLit $ LitStr "````sis``s``sii`k`s``s`kski", -- 31
 SLit $ LitStr "```ss```sss`si`k``s``s`kski", -- 32
 SLit $ LitStr "````s`s``ssi``ssk`s``s`kski", -- 33
 SLit $ LitStr "`````si`s`ss`s``ssk`s``s`kski", -- 34
 SLit $ LitStr "````s`s`si``s``sssk`s``s`kski", -- 35
 SLit $ LitStr "````si`si```sss``s`kski", -- 36
 SLit $ LitStr "````sii```s``s`ssss``s`kski", -- 37
 SLit $ LitStr "`````s`s``si``si`s`sis``s`kskii", -- 38
 SLit $ LitStr "``````sss``ssss``s`kski", -- 39
 SLit $ LitStr "````s``s`s``ssiss``s`kski", -- 40
 SLit $ LitStr "````s``ss``s`s``ssiss``s`kski", -- 41
 SLit $ LitStr "`````sis``ss`sk`s``s`kski", -- 42
 SLit $ LitStr "````si``sis``s`si`k`s``s`kski", -- 43
 SLit $ LitStr "````s``si``si`s``ss`ski`s``s`kski", -- 44
 SLit $ LitStr "````s`s`s`si``sss`k`s``s`kski", -- 45
 SLit $ LitStr "````s`s``s``ssk`s`sss`k`s``s`kski", -- 46
 SLit $ LitStr "````s`s``s`s``ss`ssis`k`s``s`kski", -- 47
 SLit $ LitStr "````s``ss`s`s``s`ssik`s``s`kski", -- 48
 SLit $ LitStr "````ss``s`s`ss``ssk`s``s`kski", -- 49
 SLit $ LitStr "`````sss```s`s`sis``s`kskii", -- 50
 SLit $ LitStr "````s``ss`ssi```ssk`s``s`kski", -- 51
 SLit $ LitStr "`````sss```ssi`s`k`s``s`kskii", -- 52
 SLit $ LitStr "`````s`s``s``ss``si`siis``s`kskii", -- 53
 SLit $ LitStr "`````s`sis`ss`k`s``s`kski", -- 54
 SLit $ LitStr "````ss```s`sis`ss`k`s``s`kski", -- 55
 SLit $ LitStr "````s``s`ss``ssss``s`kski", -- 56
 SLit $ LitStr "````s``ss``s`ss``ssss``s`kski", -- 57
 SLit $ LitStr "`````s`sii``ss`s`si`k`s``s`ksk`sk", -- 58
 SLit $ LitStr "`````ss``s`s```sss`s`sik`s``s`kskii", -- 59
 SLit $ LitStr "`````s``ss``ss`sk``ssk`s``s`kskii", -- 60
 SLit $ LitStr "````s``s`s``s`ssiss``s`kski", -- 61
 SLit $ LitStr "````s``ss``s`s``s`ssiss``s`kski", -- 62
 SLit $ LitStr "````s`sss``si```ssk`s``s`kski", -- 63
 SLit $ LitStr "````sss`k``s`s`s``s`kskik", -- 64
 SLit $ LitStr "`````ss``ssk`s``s`ksk`sii", -- 65
 SLit $ LitStr "````s``ss`s`s`s``sisk`s``s`kski", -- 66
 SLit $ LitStr "````s`s`s``s``ssiis`k`s``s`kski", -- 67
 SLit $ LitStr "`````sis`s```sss`k`s``s`kskii", -- 68
 SLit $ LitStr "````s`s`s``si``s`s`ssis`k`s``s`kski", -- 69
 SLit $ LitStr "````s``s`s`s``s`si`s`ksss``s`kski", -- 70
 SLit $ LitStr "````s``s``s``sssskk`s``s`ksk`sk", -- 71
 SLit $ LitStr "````s`sss``s`si`k`s``s`kski", -- 72
 SLit $ LitStr "`````s`s``s`ss``s`ssks``s`kskii", -- 73
 SLit $ LitStr "````s``s`si``s``sssss``s`kski", -- 74
 SLit $ LitStr "````s``ss``s`si``s``sssss``s`kski", -- 75
 SLit $ LitStr "`````s`sii`s`s``sik`k`s``s`kski", -- 76
 SLit $ LitStr "`````s``ss``si`si``ssk`s``s`kskii", -- 77
 SLit $ LitStr "````s``s`s`s`k``s`ssk``sski`s``s`kski", -- 78
 SLit $ LitStr "````s``s`s``s`s``si`k`siiss``s`kski", -- 79
 SLit $ LitStr "````s``sis``s`sii`s``s`kski", -- 80
 SLit $ LitStr "````sis``ss`k`s``s`kski", -- 81
 SLit $ LitStr "````si``s`s`ss`ss`s```sss`ksk", -- 82
 SLit $ LitStr "````sis``s`k```ssk`s``s`ksksi", -- 83
 SLit $ LitStr "````sis```ssk``si`k`s``s`kski", -- 84
 SLit $ LitStr "````s``s``s`ssiii`s``s`kski", -- 85
 SLit $ LitStr "````sis``s``ssi`k`k`s``s`kski", -- 86
 SLit $ LitStr "`````ss`s``sis``ssk`s``s`kski", -- 87
 SLit $ LitStr "````s`si```ssi``ssk`s``s`kski", -- 88
 SLit $ LitStr "````s`s``s``ssik`s`si`k`s``s`kski", -- 89
 SLit $ LitStr "`````s``s`s`s`ss``siss``s`kskii", -- 90
 SLit $ LitStr "````s``sis``s``sski`s``s`kski", -- 91
 SLit $ LitStr "````si`s``sis```ssk`s``s`kski", -- 92
 SLit $ LitStr "````s``s````sss``ssss``siss``s`kski", -- 93
 SLit $ LitStr "````s``s``sii`si``ssk`s``s`ksk`sk", -- 94
 SLit $ LitStr "`````s``s``s`s`s`s`s`kssis``s`kskii", -- 95
 SLit $ LitStr "`````s``s`sii``s``ssik`s``s`kskii", -- 96
 SLit $ LitStr "`````s`s``s`s`k`s`siis``s`kskii", -- 97
 SLit $ LitStr "````s`ss``sss``si`k`s``s`kski", -- 98
 SLit $ LitStr "````s`s`s``sis``sss`k`s``s`kski", -- 99
 SLit $ LitStr "````sii````s``ssik`s``s`kskii", -- 100
 SLit $ LitStr "````s``s`s``s``sis`ksss``s`kski", -- 101
 SLit $ LitStr "````s``ss``s`s``s``sis`ksss``s`kski", -- 102
 SLit $ LitStr "`````si``s`sis``ss`ks``s`kski", -- 103
 SLit $ LitStr "`````sis```ssi`s`k`s``s`kskii", -- 104
 SLit $ LitStr "````s`s``s`s`s``sssks`k`s``s`kski", -- 105
 SLit $ LitStr "````s``s`s```sis``ss`skss``s`kski", -- 106
 SLit $ LitStr "````s``s```sss``sis`s`sis`k`s``s`kski", -- 107
 SLit $ LitStr "````s``s`k``sss`sis``s`kski", -- 108
 SLit $ LitStr "````s``ss``s`k``sss`sis``s`kski", -- 109
 SLit $ LitStr "`````s`k``s``siss``sss`k`s``s`kskii", -- 110
 SLit $ LitStr "````s``ss```s`sss`k`sii`s``s`kski", -- 111
 SLit $ LitStr "````s``ss``s`ss``siki`s``s`kski", -- 112
 SLit $ LitStr "````s``s`k``s`ss``s`ssisk`s``s`kski", -- 113
 SLit $ LitStr "````s`s``s``sss``s`k`siks``s`ksk`ki", -- 114
 SLit $ LitStr "````s`s``s``sss``s`k`siks``s`kski", -- 115
 SLit $ LitStr "````s````s`ssi``s`ks``sskii`s``s`kski", -- 116
 SLit $ LitStr "````s``ss``s`s``sskii`s``s`kski", -- 117
 SLit $ LitStr "````si``s`ssi```ssk`s``s`kski", -- 118
 SLit $ LitStr "````s``si`s``s``sii``sski`s``s`kski", -- 119
 SLit $ LitStr "````s``s`si``ss``s``sisss``s`kski", -- 120
 SLit $ LitStr "``````sis```ss`ss`kss``s`kski", -- 121
 SLit $ LitStr "`````ss`s`s`s``s``siiss`k`s``s`kski", -- 122
 SLit $ LitStr "````s`s`s``si``s``siiss`k`s``s`kski", -- 123
 SLit $ LitStr "`````ss`s`s`s``si``s``siiss`k`s``s`kski", -- 124
 SLit $ LitStr "````s`s`s`ss``ssk`s``s`ksk`sk", -- 125
 SLit $ LitStr "````s``si``ss``s`s`kski`s``s`kski", -- 126
 SLit $ LitStr "````sis``s`s``sii`k`s``s`kski", -- 127
 SLit $ LitStr "````sii``s``s`si`k`s``s`kskii", -- 128
 SLit $ LitStr "`````s`s```s`sss``si`sks``s`kskii", -- 129
 SLit $ LitStr "````s`s``s`sss``ss``ssk`k`s``s`kski", -- 130
 SLit $ LitStr "````s``s``s`s`si``s`kskki`s``s`kski", -- 131
 SLit $ LitStr "````s``ss`s``ss`s`s``sisk`s``s`kski", -- 132
 SLit $ LitStr "````s```sik`s`s`s``sisk`k`s``s`kski", -- 133
 SLit $ LitStr "`````s``s``s`si``sss``si``siss``s`kskii", -- 134
 SLit $ LitStr "````s`s`s`s`sis`k`s``s`kski", -- 135
 SLit $ LitStr "`````ss`s`s`s`s`sis`k`s``s`kski", -- 136
 SLit $ LitStr "````s`s`s``si`s`sis`k`s``s`kski", -- 137
 SLit $ LitStr "`````ss`s`s`s``si`s`sis`k`s``s`kski", -- 138
 SLit $ LitStr "````s`s`s``si``si`s`sis`k`s``s`kski", -- 139
 SLit $ LitStr "`````ss`s`s`s``si``si`s`sis`k`s``s`kski", -- 140
 SLit $ LitStr "````s`s`s``si``si``si`s`sis`k`s``s`kski", -- 141
 SLit $ LitStr "`````s`s``s`ss``si``s`ssks``s`kskii", -- 142
 SLit $ LitStr "````s``sii``s``s``s``sssskk`s``s`kski", -- 143
 SLit $ LitStr "````s`s`s`ssi`s``s`kski", -- 144
 SLit $ LitStr "````s``ssk`s`s`ss`s``s`kski", -- 145
 SLit $ LitStr "````s``si``si`s`s`ssi`s``s`kski", -- 146
 SLit $ LitStr "````s``si``si``si`s`s`ssi`s``s`kski", -- 147
 SLit $ LitStr "````s``s``sii``s``ss``ssiki`s``s`kski", -- 148
 SLit $ LitStr "````s``s`s````sss`k``sskski`s``s`kski", -- 149
 SLit $ LitStr "````s``si``ssk``s`sii`s``s`kski", -- 150
 SLit $ LitStr "````s``s`s`k`s`ssi``ssk`s``s`kski", -- 151
 SLit $ LitStr "`````s`s`s``s``si`s`s`ksss``s`kskii", -- 152
 SLit $ LitStr "````s``s`s`s`s``ssiki`s``s`kski", -- 153
 SLit $ LitStr "````s``s``s``ss`k`ssskk`s``s`kski", -- 154
 SLit $ LitStr "`````s`s`s``ss``ssks``s`kskii", -- 155
 SLit $ LitStr "````s`s``si`sii`s``s`kski", -- 156
 SLit $ LitStr "````sis```ss``ssk`s``s`kski", -- 157
 SLit $ LitStr "`````s``s`s``ss`ssss`k`s``s`kskii", -- 158
 SLit $ LitStr "````s`s`s``s`s``sii``ssks`k`s``s`kski", -- 159
 SLit $ LitStr "````s``s`s``ss``s`sskss``s`kski", -- 160
 SLit $ LitStr "````s`sis```ss``ssk`s``s`kski", -- 161
 SLit $ LitStr "````sis```ss`ss`k`s``s`kski", -- 162
 SLit $ LitStr "`````s`s``si``s`ss``si`sis``s`kskii", -- 163
 SLit $ LitStr "`````s``ss``si`si``s``sssk`s``s`kskii", -- 164
 SLit $ LitStr "````s`si``s`si``ssk`s``s`kski", -- 165
 SLit $ LitStr "`````si`s`s`k`s`si`s``ssk`s``s`kski", -- 166
 SLit $ LitStr "````s`si``s``ss``sik``ssk`s``s`ksk`sk", -- 167
 SLit $ LitStr "````s``ss`s`s``s``si`ss`skk`s``s`kski", -- 168
 SLit $ LitStr "````ss``s``s`ssii`s``s`kski", -- 169
 SLit $ LitStr "````ss```ss`s`si`s`ss`k`s``s`kski", -- 170
 SLit $ LitStr "````s``s`s``s``s``s`ssiiiss``s`kski", -- 171
 SLit $ LitStr "````s``s`si``s``s`sssss``s`kski", -- 172
 SLit $ LitStr "````s``s``s``s`sss``sskki`s``s`kski", -- 173
 SLit $ LitStr "````s`s```sii``s`s`ssks`k`s``s`kski", -- 174
 SLit $ LitStr "`````s``si`ss``si``ssk`s``s`kskii", -- 175
 SLit $ LitStr "````s``s`s````sis`s`sskss``s`kski", -- 176
 SLit $ LitStr "````s`s`s``ss``ss`sks`k`s``s`kski", -- 177
 SLit $ LitStr "`````ss`s`s`s``ss``ss`sks`k`s``s`kski", -- 178
 SLit $ LitStr "````s`s`s``si``ss``ss`kis`k`s``s`kski", -- 179
 SLit $ LitStr "````s``s`k``sss``s``sskss``s`kski", -- 180
 SLit $ LitStr "````s``s`s`ss``s`k``ssski`s``s`kski", -- 181
 SLit $ LitStr "````s`s``si``s``s`ksski`s``s`kski", -- 182
 SLit $ LitStr "````s``s`sss``sss``s`kski", -- 183
 SLit $ LitStr "````s``s`s``siss``sss``s`kski", -- 184
 SLit $ LitStr "`````sis``s``sss`k`ks``s`kski", -- 185
 SLit $ LitStr "````s``ss``s`k`s`si``s`ssss``s`kski", -- 186
 SLit $ LitStr "````s````s`ssi``s`ks`s``sisss``s`kski", -- 187
 SLit $ LitStr "````s`s`s``s`s``s``si``ssikik`s``s`kski", -- 188
 SLit $ LitStr "`````ss``s`ks``s``s`ks`ssk`s``s`kskii", -- 189
 SLit $ LitStr "````s`s``ss``s``sii`sk`ss`k`s``s`kski", -- 190
 SLit $ LitStr "`````ss``s``ss``ss``sik``ssk`s``s`kskii", -- 191
 SLit $ LitStr "`````s``ssi``s`s`ksk`s``s`kskii", -- 192
 SLit $ LitStr "````s`s``s`s`k``ssk`sis``s`kski", -- 193
 SLit $ LitStr "````s``ss`s``s`s`k``ssk`sis``s`kski", -- 194
 SLit $ LitStr "````s``ss```ssk`sii`s``s`kski", -- 195
 SLit $ LitStr "````ss```ss`ss``ssk`s``s`kski", -- 196
 SLit $ LitStr "````ss```ss`s`s`si`s`ss`k`s``s`kski", -- 197
 SLit $ LitStr "``````s`s`ssk`s``si`s``sik`k`s``s`kskii", -- 198
 SLit $ LitStr "`````ssi``s``s`s``ssss`k`sk``s`kski", -- 199
 SLit $ LitStr "````s``s`s`s`siss``s`kski", -- 200
 SLit $ LitStr "````s``s`s`s``ssiss``s`kski", -- 201
 SLit $ LitStr "````s``ss``s`s`s``ssiss``s`kski", -- 202
 SLit $ LitStr "````s``ss``ss``s`s`s``ssiss``s`kski", -- 203
 SLit $ LitStr "````s`s``s`si``ss``s`ssks`k`s``s`kski", -- 204
 SLit $ LitStr "````s`s`s`si``s``s`ssss`k`s``s`kski", -- 205
 SLit $ LitStr "````s```s`si``s`k`sss``ss`kss``s`kski", -- 206
 SLit $ LitStr "``s``s`ksk````s```s`si``s`k`sss``ss`kss``s`kski", -- 207
 SLit $ LitStr "````s``s`si``s``s`s`sisss``s`kski", -- 208
 SLit $ LitStr "````s``ss``s`si``s``s`s`sisss``s`kski", -- 209
 SLit $ LitStr "````s``s`ss``sss``s``siss``s`kski", -- 210
 SLit $ LitStr "````s`ss`s`s``s`ssi`k`s``s`kski", -- 211
 SLit $ LitStr "````s``ss``s`k``s`sissk`s``s`kski", -- 212
 SLit $ LitStr "````s``ss``s`k``s`s`s`k`ssssk`s``s`kski", -- 213
 SLit $ LitStr "````s``ss`k```s`sii`s`s``sikk`s``s`kski", -- 214
 SLit $ LitStr "````s``ss``s```s`sis`s``sikki`s``s`kski", -- 215
 SLit $ LitStr "`````sis`s`ss`k`s``s`kski", -- 216
 SLit $ LitStr "````ss```sis`s`ss`k`s``s`kski", -- 217
 SLit $ LitStr "````s``ss``s`si``si`ssk`s``s`kski", -- 218
 SLit $ LitStr "````ss``ss``ss```sis`s`ss`k`s``s`kski", -- 219
 SLit $ LitStr "````s````s`s`sii`s`k`ssss``s`ksk``s``s`kski", -- 220
 SLit $ LitStr "````s``s``s``ss`k``si`ssskk`s``s`kski", -- 221
 SLit $ LitStr "````s``si``s``s`s``s`ssisss``s`kski", -- 222
 SLit $ LitStr "````s``ss``s`s``s`ssiss``s`ksk``s``s`kski", -- 223
 SLit $ LitStr "````s``s```s`s`sii``s`k`sskss``s`kski", -- 224
 SLit $ LitStr "```s```s``sss``ssk`s``s`kskki", -- 225
 SLit $ LitStr "`````s``sss``ssk`s``s`kskii", -- 226
 SLit $ LitStr "````s``s`ks``s``sss``sski`s``s`kski", -- 227
 SLit $ LitStr "`````s``si``si``sss``ssk`s``s`kskii", -- 228
 SLit $ LitStr "````s``s`k``ss``si`ki``ssii`s``s`kski", -- 229
 SLit $ LitStr "````s`s``ss``s``sss``s`k`siks``s`kski", -- 230
 SLit $ LitStr "````s`s``s`s`k``s`ss`s`siks`k`s``s`ksk`sk", -- 231
 SLit $ LitStr "````s``ss`k```s`ssi``ss`s`sik`s``s`kski", -- 232
 SLit $ LitStr "````ss```s`ssi``ss`s`si`k`s``s`ksk``s``s`kski", -- 233
 SLit $ LitStr "`````ss``ss`s``s`sss`s`si`k`s``s`ksk``s``s`kski", -- 234
 SLit $ LitStr "````````sss``ssss``s`kski``````sss``siss``s`kskii", -- 235
 SLit $ LitStr "`````si``sss`s``s``ssk`sk`k`s``s`kski", -- 236
 SLit $ LitStr "`````s`s``s`s`ks``s`ssi``ssk`s``s`kskii", -- 237
 SLit $ LitStr "````````sss`s`ks`ss`s`k``ssks``s`ksk``s``s`kski", -- 238
 SLit $ LitStr "````s``s`k`s`s``s`ksss``ssk`s``s`kski", -- 239
 SLit $ LitStr "````s``s``si``ss``sik``siki`s``s`kski", -- 240
 SLit $ LitStr "`````s``s`s`s`s`siss`k`s``s`kskii", -- 241
 SLit $ LitStr "`````s``s`s``si`s`s`siss`k`s``s`kskii", -- 242
 SLit $ LitStr "````s`s`s`s``s`ksss`k`s``s`kski", -- 243
 SLit $ LitStr "````s```s`sis``s`ksss`k`s``s`kski", -- 244
 SLit $ LitStr "````s`s`s``si`s``s`ksss`k`s``s`kski", -- 245
 SLit $ LitStr "`````s```si`s`ss``ssis`k`s``s`kskii", -- 246
 SLit $ LitStr "````s``s```ssi``sss``s`siss``s`ksk`ki", -- 247
 SLit $ LitStr "````s``s```ssi``sss``s`siss``s`kski", -- 248
 SLit $ LitStr "````s``s`s```sss`s`s``s`sskki`s``s`kski", -- 249
 SLit $ LitStr "````s``ss`s``s``s`kss`ssk`s``s`kski", -- 250
 SLit $ LitStr "````s`s`s`k``s``s`si``si`kiis`k`s``s`kski", -- 251
 SLit $ LitStr "```s`s``ss`k``si``si`ski`s``s`ksk", -- 252
 SLit $ LitStr "````s``s`s``s`s`s`siis`k`sk``s`kski", -- 253
 SLit $ LitStr "````s`k``s`ss``s`ssk``ssk`s``s`kski", -- 254
 SLit $ LitStr "`````s`sss``si`sk`s``s`kski", -- 255
 SLit $ LitStr "```s``ssii``s``s`kski"] -- 256


-- \m n -> m I (n I (op m n))
--
-- The `lazyk` interpreter can compute `op` on machine integers. To do this, it
-- must evaluate both arguments first. This does not change the result only if
-- the term also evaluates both arguments. `op` alone does not always do this:
-- for example, `0 * y` does not evaluate `y`.
--
-- A numeral applied to `I` is `I`. Thus the value of this term is `op m n`,
-- but to reduce it, the term must evaluate `m` and `n`. This is also the
-- semantics of Int in Haskell.
--
-- `lazyk` recognizes these exact terms.
strictInt :: String -> SKI
strictInt op = SLit $ LitStr $ "``s``s`ks``s`kk``si`ki``s`k`s``si`ki" ++ op

builtins = [
 ("+", strictInt "``si`k`s``s`ksk"),
 ("-", strictInt "``s`k`s`k```sii``s``s`ks``s`k`s``si`k`kk``s`k`s`k`s``s`ksk``s``s`ks``s`kk``sii`k``s``s``si`k`kk``si`kii`k`k`ki``s`k`s``si`k``s``s``si`k`kk``si`kii``s`kk``s``si`k``s`k`sik`k`k`ki"),
 ("*", strictInt "``s`ksk"),
 ("div", strictInt "``s`k`s```ss`s``s`ks``s`kk``s`k`s``s`ks``s`kk``s``s`ks``s`k`s``si`k`kk`s`k`s``s`ksk`k`k`ki``s`kk``si`k``s``s``si`k`kk``si`kii`k``sii``s`kk``s`k`si``s`kk``s``si`k``s`k`sik`k`k`ki"),
 ("mod", strictInt "``s`k`s```ss`s``s`ks``s`kk``s`k`s``s`ks``s``s`ks``s`kk``s`ks`s``si`k`kk`k``s`kk``s`k```sii``s``s`ks``s`k`s``si`k`kk``s`k`s`k`s``s`ksk``s``s`ks``s`kk``sii`k``s``s``si`k`kk``si`kii`k`k`ki``s``s``si`k`kk``si`kii``s`kk``si`k``s``s``si`k`kk``si`kii`k``sii``s`kk``s`k`si``s`kk``s``si`k``s`k`sik`k`k`ki"),
 ("&eq", strictInt "``s`k`s`k``si`kk``s`k`s``si`k``si`k`ki``s`kk``s``si`k``s`k`s``si`k`kik`k``s``si`kk`k```sii``s`k``s`k`s``si`k`kik``sii"),
 ("&neq", strictInt "``s`k`s`k``si`kk``s`k`s``si`k``si`k`ki``s`kk``s``si`k``s`k`s``si`kkk`k``s``si`k`ki`k```sii``s`k``s`k`s``si`kkk``sii"),
 ("primLeInt", strictInt "``s``s`ks``s`kk``s``si`k``s`k`sik`k`kk`k``s``si`k``s`k`sik`k`k`ki"),
 ("primGeInt", strictInt "``s`k`s``s``si`k``s`k`sik`k`kk``s`kk``s``si`k``s`k`sik`k`k`ki"),
 ("primLtInt", strictInt "``s`k`s``s``si`k``s`k`sik`k`k`ki``s`kk``s``si`k``s`k`sik`k`kk"),
 ("primGtInt", strictInt "``s``s`ks``s`kk``s``si`k``s`k`sik`k`k`ki`k``s``si`k``s`k`sik`k`kk"),
 ("&&", SLit $ LitStr "``ss`k`k`ki"),
 ("||", SLit $ LitStr "``si`kk"),
 (".", SLit $ LitStr "``s`ksk"),
 ("Y", SLit $ LitStr "```ss`s``s`ksk`k``sii"),
 ("U", SLit $ LitStr "``s``s`ks``s``s`ksk`k``si`kk`k``si`k`ki"),
 ("cons", SLit $ LitStr "``s``s`ks``s`kk``s`ks``s`k`sik`kk"),
 ("nil", SLit $ LitStr "`kk"),
 -- `&con q p k` is the Scott encoding of a constructor that has `k` fields,
 -- `p` constructors before it and `q` constructors after it in its type:
 -- `\a1..ak f1..fn -> f(p+1) a1..ak`, where `n = p+1+q`.
 -- `lazyk` recognizes this exact term.
 ("&con", SLit $ LitStr "``s``s`ks``s`k`s`ks``s`k`s`k`s``si`k``s``s`ks``s`kk``s`ksk`k``s``s`ks``s`kks`kk``s`k`s`kk``s`k`s``s`ks``s`kk``si`kk``s`kk``s`ks``s`kk``si`kk`k`k`ki"),
 ("IF", SVar "i"),
 ("ord", SVar "i"),
 ("chr", SVar "i")]

skiError = SVar "i"

-- The result is the Lazy K program, so the combinators come out in lower
-- case.
expandBltin :: SKI -> SKI
expandBltin (SAp (SVar "error") _) = skiError
expandBltin (SVar "error") = SAp (SVar "k") skiError
expandBltin (SAp e1 e2) = SAp (expandBltin e1) (expandBltin e2)
-- Nearly all variables are S, K and I; looking them up in builtins would
-- compare each with every name there, which is slow in Lazy K.
expandBltin (SVar [c]) | c == 'S' = SVar "s"
                       | c == 'K' = SVar "k"
                       | c == 'I' = SVar "i"
expandBltin (SVar v) = case lookup v builtins of
                         Just e -> e
                         Nothing -> (SVar v)
expandBltin (SLit (LitInt n)) = churchnums !! n
expandBltin (SLit (LitChar (c:_))) = churchnums !! ord c
