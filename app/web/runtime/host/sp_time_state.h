// SPDX-License-Identifier: AGPL-3.0-or-later
#ifndef SP_TIME_STATE_H
#define SP_TIME_STATE_H
#include <mruby.h>
// Defines SonicPi::TimeState::Session, the runtime's scheduler and Time State, which is Rust (runtime/time-state).
void sp_define_time_state(mrb_state *mrb);
#endif
