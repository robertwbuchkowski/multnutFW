#' A function to reduce growth by reducing assimilation.
#'
#' @param usin The input community.
#' @param output_limitation Should the nutrient limitation included in the output as a second object?
#' @param cannibalism_reduction Should the code be able to reduce cannibalism and print out the reduction factor as a third object if no solution is found?
#' @param biomass_weight_preference Should the preference matrix be weighted by biomass inside this function? Default, False, assumes that you have already done this with the function biomass_weight_preferences or don't want to weight by biomass.
#' @return The modified community with a lower carbon assimilation efficiency when necessary.
#' @export
correct_assimilation = function(usin, output_limitation = FALSE,cannibalism_reduction = FALSE, biomass_weight_preference = FALSE){

  # Weight preferences if needed:
  if(biomass_weight_preference){
    usin = biomass_weight_preferences(usin)
  }

  # Produce a vector to print/output the nutrient limitation of each organism:
  nutlim <- rep(NA, dim(usin$imat)[1])

  # Save original imat:
  imat_orig <- usin$imat

  for(redrate in rev(seq(0.1, 1, 0.01))){

    if(redrate == 0.99 & !cannibalism_reduction) stop("Correction was unsuccessful. This is likely because cannibalism is too large in one of the populations, thus making increased carbon loss impossible to maintain. You can allow the function to reduce cannibalism to find a solution in the options.")

    if(redrate == 0.99) warning("No solution found with current community. Rates of cannibalism are being reduced to make the system solvable.")

    # Load the starting point before modifcation
    usin$imat <- imat_orig
    # Modify cannibalism if needed to reach a solution
    diag(usin$imat) = diag(usin$imat)*redrate

    usin$imat = sweep(usin$imat, 1, rowSums(usin$imat), FUN = "/")
    usin$imat[!is.finite(usin$imat)] = 0 # Replace non-finite values with 0 because total consumption was zero in this case

    #Identify the species that need correction by having negative mineralization and canIMM == 0 and more than 1 prey item
    species = unname(which(apply(do.call("rbind", comana(usin)$mineralization)* # This is the mineralizaiton
                                   do.call("rbind",lapply(usin$prop$general, function(x) (1-x$canIMM))), # This means that if canIMM == 1 the negative number is multiplied by zero and removed so that the test of needing correction fails. If canIMM ==0, then the numbers are left as is.
                                 2, function(x) any(x < 0))
    ))

    # Solve the new respiration rates with consumption rates:

    # Separate the imat and prop:
    imat = usin$imat # row values of imat sets predator feeding preferences!
    prop = usin$prop$general # properties of each trophic species
    assim = usin$prop$assimilation # the assimilation matrices
    Nnodes = dim(imat)[1] # Number of nodes in the food web

    # Create a vector for the consumption rates
    temp_mat = -1*t(imat)

    temp_mat[!is.finite(temp_mat)] = 0 # Replace non-finite values with 0 because total consumption was zero in this case

    # Prepare feeding options for code below:
    temp_mat2 = imat

    temp_mat2[!is.finite(temp_mat2)] = 0 # Replace non-finite values with 0 because total consumption was zero in this case

    # Save the preference matrix:
    preference_matrix = -1*t(temp_mat)

    # Calculate the vector weighted assimilation efficiencies:
    assimpref = rowSums(assim$Carbon*preference_matrix)

    # Replace any zeros with 1, because they mean no assimilation but are necessary for a solution:
    assimpref[assimpref == 0] = 1

    # Create a vector for the consumption rates
    diag(temp_mat) = prop$Carbon$p*assimpref + diag(temp_mat) # Add in production and assimilation efficiency terms on the diagonal.

    # Correct columns to correct respiration:
    temp_mat3 = matrix(0, nrow = Nnodes, ncol = length(species))

    temp_mat4 = diag(c(prop$Carbon$B[species]), nrow = length(species), ncol = length(species))

    temp_mat5 = matrix(0, nrow = Nnodes, ncol = Nnodes)

    # Add in the limiting elements:
    for(sp in species){
      # Separate the imat and prop:
      imat = usin$imat # row values of imat sets predator feeding preferences!
      prop = usin$prop$general # properties of each trophic species
      assim = usin$prop$assimilation # the assimilation rates for each species
      # mineralization = comana(usin)$mineralization
      Fij = comana(usin)$fmat$Carbon
      Nnodes = dim(imat)[1] # Number of nodes in the food web
      AIJ = comana(usin)$AIJ

      Ek = lapply(AIJ, function(x) {(prop$Carbon$E[sp]*prop$Carbon$B[sp]) + sum(x[sp,]*Fij[sp,])})

      nutlim[sp] = names(AIJ)[which.min(Ek)]

      temp_mat5[sp,sp] = sum(AIJ[[which.min(Ek)]][sp,]*temp_mat2[sp,])

      temp_mat3[sp,which(species == sp)] = -prop$Carbon$B[sp]
    }

    # Combine to form the matrix Ahat:

    temp_mat = rbind(temp_mat, temp_mat5[species,])

    temp_mat = cbind(temp_mat, rbind(temp_mat3, temp_mat4))

    bvec = c(prop$Carbon$d*prop$Carbon$B + prop$Carbon$E*prop$Carbon$B + prop$Carbon$Ehat*prop$Carbon$B, -prop$Carbon$E[species]*prop$Carbon$B[species])

    solution = base::solve(temp_mat,bvec)

    if(all((solution > 0) | (abs(solution) < sqrt(.Machine$double.eps)))){
      break
    }
  }

  if(!all((solution > 0) | (abs(solution) < sqrt(.Machine$double.eps)))) stop("Solution not found. Reducing cannibalism to zero was not enough to solve the system.")

  # Confirm that this solution robust
  rc <- rcond(temp_mat)

  if (rc < .Machine$double.eps) {
    stop("The food web matrix is singular, so consumption rates are not uniquely ",
         "determined. Check for nodes that are not connected to a basal resource ",
         "or have zero production efficiency (p).")
  }
  if (rc < 1e-8) {
    warning("The food web matrix is nearly singular (rcond = ", signif(rc, 3),
            "). Consumption rates may be very sensitive to small parameter changes.")
  }

  nutlim[is.na(nutlim)] = "Carbon"

  # Up this this point it is the same as correct_respiration, because we are solving for the same overflow carbon. The difference going forward is that we assign it to unassimilated pool instead of the respired pool.

  assimhattemp = rep(0, Nnodes)

  assimhattemp[species] = solution[c((Nnodes+1) : (Nnodes + length(species)))]

  consumout = imat*solution[1:Nnodes]

  assimhattemp2 = (usin$prop$general$Carbon$d*usin$prop$general$Carbon$B + usin$prop$general$Carbon$E*usin$prop$general$Carbon$B + usin$prop$general$Carbon$Ehat*usin$prop$general$Carbon$B + colSums(consumout))/(usin$prop$general$Carbon$p*rowSums(usin$prop$assimilation$Carbon*consumout))

  assimhattemp2[!is.finite(assimhattemp2)] = 1

  assimhat = rep(1, Nnodes)

  assimhat[species] = assimhattemp2[species]

  if(any(assimhat < 0)) stop("Error in correct_assimilation. Producing negative assimilate rates.")

  # Add in the new assimilation rates:
  usin$prop$assimilation$Carbon = assimhat*usin$prop$assimilation$Carbon

  # Reset to one:
  usin$prop$assimilation$Carbon[usin$imat == 0] = 1


  if(cannibalism_reduction){
    limitation = data.frame(ID = colnames(usin$imat),
                            `Limiting_nutrient` = nutlim)

    return(list(usin,limitation, redrate = diag(usin$imat) / diag(imat_orig)))
  }else{
    if(output_limitation){
      limitation = data.frame(ID = colnames(usin$imat),
                              `Limiting_nutrient` = nutlim)

      return(list(usin,limitation))
    }else{
      return(usin)
    }
  }
}
