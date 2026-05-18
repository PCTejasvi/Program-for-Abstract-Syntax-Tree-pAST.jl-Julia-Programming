
using Graphs
using GraphMakie
using NetworkLayout
using CairoMakie
using GLMakie
using MacroTools
using GraphPlot

function wrap_label(text::String, max_length::Int)
    words = split(text, ' ')
    lines = String[]
    current_line = ""

    for word in words
        if length(current_line) + length(word) + 1 ≤ max_length
            current_line *= (isempty(current_line) ? "" : " ") * word
        else
            push!(lines, current_line)
            current_line = word
        end
    end

    push!(lines, current_line)
    return join(lines, "\n")
end

function build_graph(expr)
    g = SimpleDiGraph()
    labels = String[]
	num_r1=num_r
    build_graph!(g, labels, expr)
    return g, labels
end


function find_and_replace_word!(search_word)
    global code                         # Use the global variable
    lines = split(code, '\n')           # Split code into lines

    # Use a regex that works for both words and symbols
    pattern = occursin(r"^\W+$", search_word) ?
        Regex(search_word) :                          # symbols like "="
        Regex("\\b" * search_word * "\\b")            # normal words

    for (i, line) in enumerate(lines)
        if occursin(pattern, line)
            # Replace matched text with "-"
            lines[i] = replace(line, pattern => "-")
            code = join(lines, "\n")                  # Update global code
            return i                                 # Return line number
        end
    end
    return -1
end


function build_graph!(g, labels, expr)
	
	a1=1
	
    solvers_list = [
    "GLPK",       # open-source linear programming
    "Gurobi",     # commercial solver, fast for LP/MIP
    "CPLEX",      # commercial
    "HiGHS",      # open-source LP/MIP solver
    "Clp",        # linear solver from COIN-OR
    "Cbc",        # mixed-integer solver from COIN-OR
    "Ipopt",      # nonlinear optimization
    "Juniper",    # MINLP (nonconvex)
    "Xpress",     # commercial
    "Mosek",      # commercial, also conic and SDP
    "OSQP",       # quadratic programming
    "SCS",        # conic solver
    "ECOS"        # conic solver
]
keywords = [
    "begin", "end",
    "if", "else", "elseif",
    "while", "for",
    "try", "catch", "finally",
    "return", "break", "continue",
    "function", "macro", "quote", "let",
    "local", "global", "const",
    "do",
    "module", "baremodule", "using", "import", "export",
    "struct", "mutable", "primitive",
    "where", "abstract", "type", "bitstype",
    "in", "isa","model (created model)"
]

	add_vertex!(g)
    top = nv(g)
	
    label = expr isa Expr ? string(expr.head) : string(expr)
    push!(labels, label)

	
	if label =="block"
	line_n=find_and_replace_word!("begin")
	labels[end] = "block [" * string(line_n)*"]"
	

	elseif label == "using"
	line_n=find_and_replace_word!("using")
	labels[end] = "using\n(IL)[" * string(line_n)*"]"
	
	
	elseif label == "JuMP"
	line_n=find_and_replace_word!(label)
	labels[end] = "JuMP\n(IJ)[" * string(line_n)*"]"
	
	elseif labels[end] in solvers_list
	line_n=find_and_replace_word!(label)
	labels[end] = labels[end] * "\n(IS)[" * string(line_n)*"]"
	
	
	elseif label == "Optimizer"
	line_n=find_and_replace_word!(label)
	labels[end] = "Optimizer\n(IO)[" * string(line_n)*"]"
	
	elseif label == "model"
	line_n=find_and_replace_word!(label)
	labels[end] = "model\n(CM)[" * string(line_n)*"]"
	
	elseif label == "Model"
	line_n=find_and_replace_word!(label)
	labels[end] = "Model\n(CLM)[" * string(line_n)*"]"
	
	elseif label == "call"
	line_n=find_and_replace_word!(label)
	labels[end] = "call\n(IF)[" * string(line_n)*"]"

	
	elseif label == "="
	line_n=find_and_replace_word!(label)
	labels[end] = "=\n(AO)[" * string(line_n)*"]"
	elseif label == "comparison"
	line_n=find_and_replace_word!(label)
	labels[end] = "==\n(COMP)[" * string(line_n)*"]"
	elseif label == "@variable"
	
	labels[end] = "@var"
	elseif label == "nothing"
	
	labels[end] = "NA"
	elseif label == "@objective"
	
	labels[end] = "@obj"
	elseif label == "@constraint"
	
	labels[end] = "@const"
	
	end

	if length(labels)>=2
		
		if labels[end-1]=="= (AO)" && !(labels[end] in keywords)
	
		line_n=find_and_replace_word!(label)
		labels[end] = labels[end] * "\n(Var)[" * string(line_n)*"]"
		end
	end
	

    if expr isa Expr
        head = expr.head
        args = expr.args

        if head == :begin
			labels[1] *= " (code started)"
            for subexpr in args
				
                child = build_graph!(g, labels, subexpr)
                add_edge!(g, top, child)
            end

        elseif head == :try
            child_try = build_graph!(g, labels, args[1])
            add_edge!(g, top, child_try)

            child_catch = build_graph!(g, labels, args[2])
            add_edge!(g, top, child_catch)

            if length(args) == 3
                child_finally = build_graph!(g, labels, args[3])
                add_edge!(g, top, child_finally)
            end

        elseif head == :if || head == :elseif
		       for arg in args
                   child_cond = build_graph!(g, labels, arg)
                   add_edge!(g, top, child_cond)
			   end

        elseif head == :while
            child_cond = build_graph!(g, labels, args[1])
            add_edge!(g, top, child_cond)

            child_body = build_graph!(g, labels, args[2])
            add_edge!(g, top, child_body)

        elseif head == :for
            loop_spec = args[1]
            body = args[2]

            if isa(loop_spec, Expr) && loop_spec.head == :(=)
                child_var = build_graph!(g, labels, loop_spec.args[1])
                add_edge!(g, top, child_var)

                child_iter = build_graph!(g, labels, loop_spec.args[2])
                add_edge!(g, top, child_iter)
            else
                child_cond = build_graph!(g, labels, loop_spec)
                add_edge!(g, top, child_cond)
            end

            child_body = build_graph!(g, labels, body)
            add_edge!(g, top, child_body)

        else
            for arg in args
                child = build_graph!(g, labels, arg)
                add_edge!(g, top, child)
            end
        end

    elseif expr isa Symbol || expr isa Number || expr isa String || expr isa Bool || expr isa Nothing
        # Already handled by label string
    elseif expr isa GlobalRef
        push!(labels, "$(expr.mod).$(expr.name)")
    elseif expr isa LineNumberNode
        push!(labels, "Line $(expr.line) in $(expr.file)")
    elseif expr isa QuoteNode
        # push!(labels, "Quote: $(expr.value)")
    else
        push!(labels, "Other: $(typeof(expr))")
    end
	
	a1=a1+1
	
    return top
	
end

function pAST()
	println("Enter the code path")
	user_path = readline()
	expr = Meta.parse( include(user_path))

	global num_r=3;
	expr = MacroTools.striplines(expr)
	g, labels = build_graph(expr)

	# Wrap labels automatically
	wrapped_labels = [wrap_label(l, 10) for l in labels]

	# === Color-coding based on node type ===
	colors = [occursin(r"= *\(Assigning", strip(node)) ? :red :
           occursin(r"^\d+$", node)   ? :green :
           occursin(r"[\+\*/]|-(?!\d)", strip(node))     ? :orange :
           :blue  # default for variables
           for node in wrapped_labels  ]

	fig,ax=graphplot(
    g,
    nlabels = wrapped_labels,
	node_color = colors,
	node_marker = :circle,                 # Shape of the node
    node_attr = (markersize = 10,),        # Controls actual node size
    layout = Buchheim(),
    nlabels_distance = 15,     # Negative value pushes text downwards
    nlabels_pos = (:S,),        # Place text below the nodes
    nlabels_attr = (color = :blue, fontsize = 10),
	nlabels_align = (:left, :center)
	)

	limits = ax.finallimits[]  # HyperRectangle
	xmax = limits.origin[1] + limits.widths[1]
	ymax = limits.origin[2] + limits.widths[2]

	text!(ax,
    "Legend:\n\nIL: Importing libaries\nIJ: Importing JuMP\nIS: Importing Solver\nIF: Internal function\nCM: Created model\nCLM: Calling model",#\nAO: Assignment operator\nvar: Variable\nCOMP: Comparison\n@var: @Variable\n@obj: @objective\n@const: @constraint\nNA: nothing ",
    
    position = (7.8, 0.9),
	align = (:left, :top),
    fontsize = 10,
    color = :black
	)

	limits = ax.finallimits[]  # HyperRectangle
	xmax = limits.origin[1] + limits.widths[1]
	ymax = limits.origin[2] + limits.widths[2]
	text!(ax,
    "\n\nAO: Assignment operator\nvar: Variable\nCOMP: Comparison\n@var: @Variable\n@obj: @objective\n@const: @constraint\nNA: nothing ",
    
    position = (10.9, 0.9),
	align = (:left, :top),
    fontsize = 10,
    color = :black
	)

	#Hide ticks and tick labels, keep axis lines
	ax.xticksvisible = false
	ax.yticksvisible = false
	ax.xticklabelsvisible = false
	ax.yticklabelsvisible = false
	
	display(fig)
	# save("myAST.svg", fig; pt_per_unit = 1)
	# save("myAST.tiff", fig)
	#save("myAST.png", fig; px_per_unit = 5.0) 
end
