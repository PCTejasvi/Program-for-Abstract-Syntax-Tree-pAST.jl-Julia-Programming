global code = """
begin
using JuMP, SCS
model = Model(SCS.Optimizer)
@variable(model, 5>=x >= 0)
@variable(model, y >= 0)
@objective(model, Max, 5x + 3y)
@constraint(model, 2x + y <= 100)
@constraint(model, x  <= 80)
optimize!(model)
end
"""

